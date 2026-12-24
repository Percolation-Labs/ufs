(* View endpoint handlers: reconstruct, replay, index, graph and checkpoints. *)

open Http_types
open Http_json
open Http_codec
open Http_response

let ( let* ) = Result.bind

let handle_reconstruct ?cache store (req : request) =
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
  | Ok (known_at, valid_at, retraction_policy) -> (
      let dir = Filename.dirname st.segment_path in
      match Retention.check_coverage ~dir ~known_at with
      | Error c ->
          json_response ~status:410 ~reason:"Gone"
            (JObject
               [
                 ("outcome", JString "limited");
                 ("min_retained_lsn", JInt c.min_retained_lsn);
                 ("requested_known_at", JInt c.requested_known_at);
                 ("error", JString c.reason);
               ])
      | Ok () ->
      let snap, src_opt =
        match cache with
        | Some c ->
            let r = Snapshot_cache.get c store ~known_at ~valid_at ~retraction_policy in
            (r.snapshot, Some r.source)
        | None ->
            let c = Snapshot_cache.create ~max_entries:1 () in
            let r = Snapshot_cache.get c store ~known_at ~valid_at ~retraction_policy in
            (r.snapshot, Some r.source)
      in
      let body =
        match (snapshot_to_json snap, src_opt) with
        | JObject fields, Some src ->
            let ckpt_used =
              match src with Snapshot_cache.Checkpoint | Snapshot_cache.Delta_cache -> true | _ -> false
            in
            JObject
              (fields
              @ [
                  ("cache_source", JString (Snapshot_cache.source_to_string src));
                  ("checkpoint_used", JBool ckpt_used);
                ])
        | j, _ -> j
      in
      json_response ~status:200 ~reason:"OK" body)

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

let handle_index = Http_walk.handle_index
let handle_graph = Http_walk.handle_graph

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
