(* Write endpoint handlers: append, append-batch and verify. *)

open Http_types
open Http_json
open Http_input
open Http_response

let ( let* ) = Result.bind

let check_authors ?actor ~bind_author inputs =
  match (bind_author, actor) with
  | true, Some a ->
      List.fold_left
        (fun acc (ev : Disk_store.append_input) ->
          match acc with
          | Error _ as e -> e
          | Ok () -> Grant_revocation.check_author_binding ~actor:a ~author:ev.author)
        (Ok ()) inputs
  | _ -> Ok ()

let forbidden_author msg =
  json_response ~status:403 ~reason:"Forbidden" (JObject [ ("error", JString msg) ])

let handle_append ?actor ?(bind_author = false) backend _store (req : request) =
  let now = now_ms () in
  let parsed =
    let* j = Json_parser.parse req.body in
    backend.with_store (fun s ->
        let st = Disk_store.stats s in
        let resolve_rev ~entity_type ~key =
          Option.map (fun (f : Frame.t) -> f.rev) (Disk_store.get_key s ~entity_type ~key)
        in
        parse_append_input ~require_request_id:backend.require_request_id ~resolve_rev
          ~default_stream:st.stream ~now j)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok input -> (
      match check_authors ?actor ~bind_author [ input ] with
      | Error msg -> forbidden_author msg
      | Ok () -> (
      match backend.append input with
      | Disk_store.Committed r ->
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("outcome", JString "committed");
                 ("request_id", JString input.request_id);
                 ("lineage", JString r.lineage);
                 ("stream", JString r.stream);
                 ("epoch", JInt r.epoch);
                 ("lsn", JInt r.lsn);
                 ("rev", JInt r.rev);
                 ("commit_ts_ms", JInt r.commit_ts_ms);
                 ("deduplicated", JBool r.deduplicated);
               ])
      | Disk_store.Rejected msg ->
          json_response ~status:409 ~reason:"Conflict"
            (JObject
               [ ("outcome", JString "rejected"); ("error", JString msg) ])
      | Disk_store.Unresolved { request_id; reason } ->
          json_response ~status:503 ~reason:"Service Unavailable"
            (JObject
               [
                 ("outcome", JString "unresolved");
                 ("request_id", JString request_id);
                 ("reason", JString reason);
               ])))

let handle_append_batch ?actor ?(bind_author = false) backend _store (req : request) =
  let now = now_ms () in
  let parsed =
    let* j = Json_parser.parse req.body in
    let* atomic, items =
      match j with
      | JArray arr -> Ok (false, arr)
      | JObject fields ->
          let* atomic =
            match List.assoc_opt "atomic" fields with
            | None | Some JNull -> Ok false
            | Some (JBool b) -> Ok b
            | Some _ -> Error "field 'atomic' must be a boolean"
          in
          (match List.assoc_opt "events" fields with
          | Some (JArray arr) -> Ok (atomic, arr)
          | Some _ -> Error "field 'events' must be a JSON array"
          | None -> Error "batch body must be a JSON array or an object with 'events'")
      | _ -> Error "batch body must be a JSON array or an object with 'events'"
    in
    backend.with_store (fun s ->
        let st = Disk_store.stats s in
        let staged = Hashtbl.create 16 in
        let resolve_rev ~entity_type ~key =
          match Hashtbl.find_opt staged (entity_type, key) with
          | Some _ as found -> found
          | None ->
              Option.map (fun (f : Frame.t) -> f.rev) (Disk_store.get_key s ~entity_type ~key)
        in
        let rec parse_all idx acc = function
          | [] -> Ok (atomic, List.rev acc)
          | item :: rest -> (
              match
                parse_append_input ~require_request_id:backend.require_request_id ~resolve_rev
                  ~default_stream:st.stream ~now item
              with
              | Ok ev ->
                  let next_rev =
                    match resolve_rev ~entity_type:ev.entity_type ~key:ev.key with
                    | None -> 1L
                    | Some r -> Int64.succ r
                  in
                  Hashtbl.replace staged (ev.entity_type, ev.key) next_rev;
                  parse_all (idx + 1) (ev :: acc) rest
              | Error msg -> Error (Printf.sprintf "event[%d]: %s" idx msg))
        in
        parse_all 0 [] items)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (atomic, inputs) -> (
      match check_authors ?actor ~bind_author inputs with
      | Error msg -> forbidden_author msg
      | Ok () ->
      let t0 = Unix.gettimeofday () in
      let outcomes = backend.append_batch ~atomic inputs in
      let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
      let committed = ref 0 in
      let deduplicated = ref 0 in
      let rejected = ref 0 in
      let unresolved = ref 0 in
      let first_reject = ref None in
      let first_unresolved = ref None in
      List.iter
        (function
          | Disk_store.Committed r ->
              incr committed;
              if r.deduplicated then incr deduplicated
          | Disk_store.Rejected msg ->
              incr rejected;
              if !first_reject = None then first_reject := Some msg
          | Disk_store.Unresolved { reason; _ } ->
              incr unresolved;
              if !first_unresolved = None then first_unresolved := Some reason)
        outcomes;
      if atomic && !rejected > 0 then
        json_response ~status:409 ~reason:"Conflict"
          (JObject
             [
               ("outcome", JString "rejected");
               ("error", JString (Option.value !first_reject ~default:"rejected"));
               ("count", JInt (Int64.of_int (List.length outcomes)));
               ("committed", JInt 0L);
               ("rejected", JInt (Int64.of_int !rejected));
             ])
      else if atomic && !unresolved > 0 then
        json_response ~status:503 ~reason:"Service Unavailable"
          (JObject
             [
               ("outcome", JString "unresolved");
               ("error", JString (Option.value !first_unresolved ~default:"unresolved"));
               ("count", JInt (Int64.of_int (List.length outcomes)));
               ("committed", JInt 0L);
               ("unresolved", JInt (Int64.of_int !unresolved));
             ])
      else
        let st_after = backend.with_store Disk_store.stats in
        let base_fields =
          [
            ("count", JInt (Int64.of_int (List.length outcomes)));
            ("committed", JInt (Int64.of_int !committed));
            ("deduplicated", JInt (Int64.of_int !deduplicated));
            ("rejected", JInt (Int64.of_int !rejected));
            ("unresolved", JInt (Int64.of_int !unresolved));
            ("elapsed_ms", JFloat elapsed_ms);
            ("committed_lsn", JInt st_after.committed_lsn);
            ("disk_bytes", JInt (Int64.of_int st_after.disk_bytes));
          ]
        in
        let fields =
          if atomic then
            let receipts =
              List.filter_map
                (function
                  | Disk_store.Committed r ->
                      Some
                        (JObject
                           [
                             ("lsn", JInt r.lsn);
                             ("rev", JInt r.rev);
                             ("deduplicated", JBool r.deduplicated);
                           ])
                  | _ -> None)
                outcomes
            in
            base_fields @ [ ("receipts", JArray receipts) ]
          else base_fields
        in
        json_response ~status:200 ~reason:"OK" (JObject fields))

let handle_verify backend =
  match backend.verify () with
  | Ok (records, last_lsn, blake2b_256) ->
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("ok", JBool true);
             ("records", JInt (Int64.of_int records));
             ("last_lsn", JInt last_lsn);
             ("blake2b_256", JString blake2b_256);
           ])
  | Error msg ->
      let status, reason =
        if String.length msg >= 4 && String.sub msg 0 4 = "raft" then
          (503, "Service Unavailable")
        else (500, "Internal Server Error")
      in
      json_response ~status ~reason
        (JObject [ ("ok", JBool false); ("error", JString msg) ])
