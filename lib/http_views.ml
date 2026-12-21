(* View endpoint handlers: reconstruct, replay, index, graph and checkpoints. *)

open Http_types
open Http_json
open Http_codec
open Http_response

let ( let* ) = Result.bind

let handle_reconstruct store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* known_opt = query_int64_opt req.query "known_at" in
    let* valid_opt = query_int64_opt req.query "valid_at" in
    let* retraction_policy =
      match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
      | None | Some "reappear" | Some "reappear_earlier" ->
          Ok Reconstruct.Reappear_earlier
      | Some "suppress" -> Ok Reconstruct.Suppress
      | Some other ->
          Error
            (Printf.sprintf
               "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
    in
    let known_at = Option.value known_opt ~default:st.committed_lsn in
    let valid_at = Option.value valid_opt ~default:Int64.max_int in
    Ok (known_at, valid_at, retraction_policy)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (known_at, valid_at, retraction_policy) ->
      let frames = Disk_store.frames_at store ~valid_at in
      let snap =
        Reconstruct.reconstruct_at_time
          ~scope:(st.lineage, st.stream)
          ~known_at
          ~valid_at
          ~retraction_policy
          frames
      in
      json_response ~status:200 ~reason:"OK" (snapshot_to_json snap)

let handle_replay store (req : request) =
  let parsed =
    let* after_opt = query_int64_opt req.query "after_lsn" in
    let* limit_opt = query_int_opt req.query "limit" in
    Ok (Option.value after_opt ~default:0L, Option.value limit_opt ~default:1000)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (after_lsn, limit) ->
      let st = Disk_store.stats store in
      let frames = Disk_store.replay store ~after_lsn ~limit in
      let wants_ndjson =
        match Option.map String.lowercase_ascii (query_nonempty req.query "format") with
        | Some "ndjson" -> true
        | _ -> (
            match Option.map String.lowercase_ascii (query_nonempty req.query "follow") with
            | Some ("true" | "1") -> true
            | _ -> false)
      in
      if wants_ndjson then
        let body =
          frames
          |> List.map (fun f -> json_to_string (frame_to_json f) ^ "\n")
          |> String.concat ""
        in
        {
          status = 200;
          reason = "OK";
          content_type = "application/x-ndjson; charset=utf-8";
          body;
        }
      else
        json_response ~status:200 ~reason:"OK"
          (JObject
             [
               ("lineage", JString st.lineage);
               ("committed_lsn", JInt st.committed_lsn);
               ("frames", JArray (List.map frame_to_json frames));
             ])

let handle_index index store (req : request) =
  let st = Disk_store.stats store in
  let idx = Secondary_index_live.index index in
  match (query_nonempty req.query "field", query_nonempty req.query "value") with
  | None, None ->
      let stat_rows =
        Secondary_index.stats idx
        |> List.map (fun (f, n) -> JObject [ ("field", JString f); ("entries", JInt (Int64.of_int n)) ])
      in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("lineage", JString st.lineage);
             ("stream", JString st.stream);
             ("fields", JArray (List.map (fun s -> JString s) (Secondary_index.indexed_fields idx)));
             ("stats", JArray stat_rows);
           ])
  | Some field, Some value -> (
      let entity_type = query_nonempty req.query "type" in
      match query_int_opt req.query "limit" with
      | Error msg -> bad_request msg
      | Ok limit_opt ->
          let limit = Option.value limit_opt ~default:100 in
          let frames = Secondary_index.query ?entity_type ~field ~value ~limit idx in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("lineage", JString st.lineage);
                 ("stream", JString st.stream);
                 ("field", JString field);
                 ("value", JString value);
                 ("count", JInt (Int64.of_int (List.length frames)));
                 ("frames", JArray (List.map frame_to_json frames));
               ]))
  | _ -> bad_request "both 'field' and 'value' are required (or omit both for index stats)"

let handle_graph store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some start_type, Some start_key -> (
      let st = Disk_store.stats store in
      let parsed =
        let* known_opt = query_int64_opt req.query "known_at" in
        let* valid_opt = query_int64_opt req.query "valid_at" in
        let* depth_opt = query_int_opt req.query "depth" in
        let* retraction_policy =
          match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
          | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
          | Some "suppress" -> Ok Reconstruct.Suppress
          | Some other ->
              Error
                (Printf.sprintf "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
        in
        Ok
          ( Option.value known_opt ~default:st.committed_lsn,
            Option.value valid_opt ~default:Int64.max_int,
            Option.value depth_opt ~default:3,
            retraction_policy )
      in
      match parsed with
      | Error msg -> bad_request msg
      | Ok (known_at, valid_at, max_depth, retraction_policy) ->
          let snap =
            Reconstruct.reconstruct_at_time
              ~scope:(st.lineage, st.stream) ~known_at ~valid_at ~retraction_policy
              (Disk_store.frames_at store ~valid_at)
          in
          let edges = Reconstruct.reachable_subgraph snap ~start_type ~start_key ~max_depth in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("lineage", JString snap.lineage);
                 ("projector_version", JString snap.projector_version);
                 ("known_at", JInt known_at);
                 ("valid_at", JInt valid_at);
                 ("start_type", JString start_type);
                 ("start_key", JString start_key);
                 ("max_depth", JInt (Int64.of_int max_depth));
                 ("edge_count", JInt (Int64.of_int (List.length edges)));
                 ("edges", JArray (List.map graph_edge_to_json edges));
                 ( "ref_observations",
                   JArray (List.map ref_observation_to_json snap.ref_observations) );
               ]))
  | _ -> bad_request "query parameters 'type' and 'key' are required"

let handle_checkpoints_list store =
  let st = Disk_store.stats store in
  let dir = Filename.dirname st.segment_path in
  let ckpts = Checkpoint.list ~dir in
  json_response ~status:200 ~reason:"OK"
    (JObject
       [
         ("lineage", JString st.lineage);
         ("stream", JString st.stream);
         ("count", JInt (Int64.of_int (List.length ckpts)));
         ("checkpoints", JArray (List.map checkpoint_to_json ckpts));
       ])

let handle_checkpoint_save store (req : request) =
  let st = Disk_store.stats store in
  let dir = Filename.dirname st.segment_path in
  let parsed =
    let* valid_opt = query_int64_opt req.query "valid_at" in
    let* retraction_policy =
      match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
      | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
      | Some "suppress" -> Ok Reconstruct.Suppress
      | Some other ->
          Error (Printf.sprintf "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
    in
    Ok (valid_opt, retraction_policy)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (valid_at, retraction_policy) -> (
      match Checkpoint.save ~dir ?valid_at ~retraction_policy store with
      | Error msg ->
          json_response ~status:500 ~reason:"Internal Server Error"
            (JObject [ ("error", JString msg) ])
      | Ok ckpt -> json_response ~status:201 ~reason:"Created" (checkpoint_to_json ckpt))
