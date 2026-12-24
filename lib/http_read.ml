(* Read endpoint handlers: health, entity, keys and history. *)

open Http_types
open Http_json
open Http_codec
open Http_response

let ( let* ) = Result.bind

let handle_health store =
  let st = Disk_store.stats store in
  json_response
    (JObject
       [
         ("status", JString "ok");
         ("lineage", JString st.lineage);
         ("stream", JString st.stream);
         ("epoch", JInt st.epoch);
         ("committed_lsn", JInt st.committed_lsn);
         ("record_count", JInt (Int64.of_int st.record_count));
         ("disk_bytes", JInt (Int64.of_int st.disk_bytes));
         ("truncated_bytes_on_open", JInt (Int64.of_int st.truncated_bytes_on_open));
         ("segment_path", JString st.segment_path);
       ])

let handle_entity store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some entity_type, Some key -> (
      let has_temporal =
        Option.is_some (query_nonempty req.query "known_at")
        || Option.is_some (query_nonempty req.query "valid_at")
        || Option.is_some (query_nonempty req.query "policy")
      in
      if not has_temporal then
        match Disk_store.get_key store ~entity_type ~key with
        | None ->
            json_response ~status:404 ~reason:"Not Found"
              (JObject [ ("found", JBool false) ])
        | Some frame ->
            json_response ~status:200 ~reason:"OK"
              (JObject (("found", JBool true) :: frame_fields frame))
      else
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
            match Retention.check_coverage ~dir:(Filename.dirname st.segment_path) ~known_at with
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
            let frames = Disk_store.key_frames store ~entity_type ~key in
            let inspected = List.length frames in
            let snap =
              Reconstruct.reconstruct_at_time
                ~scope:(st.lineage, st.stream)
                ~known_at
                ~valid_at
                ~retraction_policy
                frames
            in
            match Reconstruct.find_row ~stream:st.stream ~entity_type ~key snap with
            | None ->
                json_response ~status:404 ~reason:"Not Found"
                  (JObject
                     [
                       ("found", JBool false);
                       ("mode", JString "bitemporal");
                       ("lineage", JString st.lineage);
                       ("projector_version", JString snap.projector_version);
                       ("known_at", JInt known_at);
                       ("valid_at", JInt valid_at);
                       ("frames_inspected", JInt (Int64.of_int inspected));
                     ])
            | Some row ->
                json_response ~status:200 ~reason:"OK"
                  (JObject
                     [
                       ("found", JBool true);
                       ("mode", JString "bitemporal");
                       ("lineage", JString st.lineage);
                       ("projector_version", JString snap.projector_version);
                       ("known_at", JInt known_at);
                       ("valid_at", JInt valid_at);
                       ("frames_inspected", JInt (Int64.of_int inspected));
                       ("row", rel_row_to_json row);
                     ])))
  | _ -> bad_request "query parameters 'type' and 'key' are required"

let handle_keys store (req : request) =
  let entity_type = query_nonempty req.query "type" in
  let prefix = query_nonempty req.query "prefix" in
  match query_int_opt req.query "limit" with
  | Error msg -> bad_request msg
  | Ok limit_opt ->
      let limit = Option.value limit_opt ~default:100 in
      let st = Disk_store.stats store in
      let keys = Disk_store.list_keys ?entity_type ?prefix ~limit store in
      let key_to_json (k : Disk_store.key_summary) =
        JObject
          [
            ("entity_type", JString k.entity_type);
            ("key", JString k.key);
            ("latest_rev", JInt k.latest_rev);
            ("latest_lsn", JInt k.latest_lsn);
          ]
      in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("lineage", JString st.lineage);
             ("stream", JString st.stream);
             ("committed_lsn", JInt st.committed_lsn);
             ("count", JInt (Int64.of_int (List.length keys)));
             ("keys", JArray (List.map key_to_json keys));
           ])

let handle_history store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some entity_type, Some key -> (
      let parsed =
        let* limit_opt = query_int_opt req.query "limit" in
        let* known_opt = query_int64_opt req.query "known_at" in
        Ok (Option.value limit_opt ~default:100, known_opt)
      in
      match parsed with
      | Error msg -> bad_request msg
      | Ok (limit, known_opt) ->
          let revs =
            match known_opt with
            | None -> Disk_store.history_walk store ~entity_type ~key ~limit
            | Some known_at ->
                let all =
                  Disk_store.history_walk store ~entity_type ~key ~limit:max_int
                  |> List.filter (fun (f : Frame.t) -> f.lsn <= known_at)
                in
                let rec take n acc = function
                  | _ when n <= 0 -> List.rev acc
                  | [] -> List.rev acc
                  | x :: xs -> take (n - 1) (x :: acc) xs
                in
                take limit [] all
          in
          let known_field =
            match known_opt with None -> [] | Some k -> [ ("known_at", JInt k) ]
          in
          json_response ~status:200 ~reason:"OK"
            (JObject
               ([ ("entity_type", JString entity_type); ("key", JString key) ]
               @ known_field
               @ [ ("revisions", JArray (List.map frame_to_json revs)) ])))
  | _ -> bad_request "query parameters 'type' and 'key' are required"
