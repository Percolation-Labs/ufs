(* JSON input decoding of append events. *)

open Http_types
open Http_json

let ( let* ) = Result.bind

let req_string fields name =
  match List.assoc_opt name fields with
  | Some (JString s) when s <> "" -> Ok s
  | Some (JString _) -> Error (Printf.sprintf "field '%s' must be non-empty" name)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)
  | None -> Error (Printf.sprintf "missing required field '%s'" name)

let opt_string fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JString s) -> Ok (Some s)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)

let parse_json_int64 name = function
  | JInt n -> Ok n
  | JFloat f when Float.is_finite f && Float.trunc f = f -> Ok (Int64.of_float f)
  | _ -> Error (Printf.sprintf "field '%s' must be an integer" name)

let opt_int64_field fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some v ->
      let* n = parse_json_int64 name v in
      Ok (Some n)

let opt_nonneg_int64_field fields name =
  let* v = opt_int64_field fields name in
  match v with
  | Some n when n < 0L -> Error (Printf.sprintf "field '%s' must be non-negative" name)
  | _ -> Ok v

let parse_ref_edge ?resolve_rev ~default_stream = function
  | JObject fields ->
      let* edge_kind = req_string fields "edge_kind" in
      let* target_stream_opt = opt_string fields "target_stream" in
      let target_stream =
        match target_stream_opt with
        | Some s when s <> "" -> s
        | _ -> default_stream
      in
      let* target_type = req_string fields "target_type" in
      let* target_key = req_string fields "target_key" in
      let* target_rev_raw = opt_int64_field fields "target_rev" in
      let* pin_latest =
        match List.assoc_opt "pin_latest" fields with
        | None | Some JNull -> Ok false
        | Some (JBool b) -> Ok b
        | Some _ -> Error "field 'pin_latest' must be a boolean"
      in
      let* target_rev =
        match (pin_latest, target_rev_raw) with
        | true, Some _ -> Error "ref cannot specify both 'target_rev' and 'pin_latest'"
        | true, None -> (
            match resolve_rev with
            | None -> Error "pin_latest is unavailable in this context"
            | Some lookup -> (
                match lookup ~entity_type:target_type ~key:target_key with
                | Some rev -> Ok (Some rev)
                | None ->
                    Error
                      (Printf.sprintf "pin_latest target '%s/%s' not found" target_type target_key)))
        | false, Some r when r <= 0L -> Error "field 'target_rev' must be positive"
        | false, opt -> Ok opt
      in
      Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }
  | _ -> Error "each element in 'refs' must be a JSON object"

let parse_refs ?resolve_rev ~default_stream fields =
  match List.assoc_opt "refs" fields with
  | None | Some JNull -> Ok []
  | Some (JArray items) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | x :: xs ->
            let* edge = parse_ref_edge ?resolve_rev ~default_stream x in
            loop (edge :: acc) xs
      in
      loop [] items
  | Some _ -> Error "field 'refs' must be a JSON array"

let parse_cursor = function
  | JObject fields ->
      let* lineage = req_string fields "lineage" in
      let* stream = req_string fields "stream" in
      let* epoch = opt_int64_field fields "epoch" in
      let* lsn = opt_int64_field fields "lsn" in
      (match (epoch, lsn) with
      | Some epoch, Some lsn -> Ok { Frame.lineage; stream; epoch; lsn }
      | _ -> Error "each basis cursor needs integer 'epoch' and 'lsn'")
  | _ -> Error "each element in 'basis' must be a JSON object"

let parse_basis fields =
  match List.assoc_opt "basis" fields with
  | None | Some JNull -> Ok []
  | Some (JArray items) ->
      List.fold_right
        (fun item acc ->
          let* rest = acc in
          let* c = parse_cursor item in
          Ok (c :: rest))
        items (Ok [])
  | Some _ -> Error "field 'basis' must be a JSON array"

let parse_append_input ?(require_request_id = false) ?resolve_rev ~default_stream ~now = function
  | JObject fields ->
      let* schema = req_string fields "schema" in
      let* author = req_string fields "author" in
      let* basis = parse_basis fields in
      let* entity_type = req_string fields "entity_type" in
      let* key = req_string fields "key" in
      let* request_id_opt = opt_string fields "request_id" in
      let* request_id =
        match request_id_opt with
        | Some s when String.trim s <> "" -> Ok s
        | _ when require_request_id -> Error "missing required field 'request_id'"
        | _ -> Ok (next_request_id ())
      in
      let* commit_ts_opt = opt_int64_field fields "commit_ts_ms" in
      let commit_ts_ms = Option.value commit_ts_opt ~default:now in
      let* valid_from_opt = opt_int64_field fields "valid_from_ms" in
      let valid_from_ms = Option.value valid_from_opt ~default:commit_ts_ms in
      let* valid_to_ms = opt_int64_field fields "valid_to_ms" in
      let* kind_opt = opt_string fields "kind" in
      let* kind =
        match Option.map String.lowercase_ascii kind_opt with
        | None | Some "" | Some "live" -> Ok Frame.Live
        | Some "tombstone" -> Ok Frame.Tombstone
        | Some "retract" -> (
            let* retract_lsn = opt_int64_field fields "retract_lsn" in
            match retract_lsn with
            | Some target_lsn -> Ok (Frame.Retract target_lsn)
            | None -> Error "field 'retract_lsn' is required when kind is 'retract'")
        | Some other -> Error (Printf.sprintf "unsupported kind '%s'" other)
      in
      let payload =
        match List.assoc_opt "payload" fields with
        | None | Some JNull -> ""
        | Some (JString s) -> s
        | Some other -> json_to_string other
      in
      let* refs = parse_refs ?resolve_rev ~default_stream fields in
      let* expected_rev = opt_nonneg_int64_field fields "expected_rev" in
      let* expected_lsn = opt_nonneg_int64_field fields "expected_lsn" in
      Ok
        {
          Disk_store.request_id;
          commit_ts_ms;
          valid_from_ms;
          valid_to_ms;
          entity_type;
          key;
          kind;
          schema;
          author;
          basis;
          refs;
          payload;
          expected_rev;
          expected_lsn;
        }
  | _ -> Error "append event must be a JSON object"
