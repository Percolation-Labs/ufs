(* Universal Functions service emitting typed domain events to Recollect (UFS).
   Configure the target server with RECOLLECT_URL (default http://127.0.0.1:7420). *)

type recollect_error =
  | Invalid_request of string
  | Payload_conflict of string
  | Storage_unavailable of string

type sensor_reading = {
  request_id : string;
  sensor_id : string;
  temp_c : int;
  valid_from_ms : int;
}

type evidence_ref = {
  edge_kind : string;
  target_type : string;
  target_key : string;
  target_rev : int;
}

type decision_event = {
  request_id : string;
  decision_id : string;
  verdict : string;
  valid_from_ms : int;
  refs : evidence_ref list;
}

type reading_correction = {
  request_id : string;
  sensor_id : string;
  corrected_temp_c : int;
  valid_from_ms : int;
  valid_to_ms : int;
}

type append_receipt = {
  lineage : string;
  stream : string;
  lsn : int;
  rev : int;
  deduplicated : bool;
}

type reconstruct_query = {
  known_at : int;
  valid_at : int;
}

type truth_row = {
  entity_type : string;
  key : string;
  rev : int;
  lsn : int;
  payload : string;
}

type evidence_alert = {
  decision_key : string;
  edge_kind : string;
  target_type : string;
  target_key : string;
  status : string;
}

type truth_snapshot = {
  lineage : string;
  known_at : int;
  valid_at : int;
  canonical_hash : string;
  rows : truth_row list;
  evidence_observations : evidence_alert list;
}

(* --- Private Recollect HTTP/1.1 adapter (RECOLLECT_URL) --- *)

let recollect_url () =
  match Sys.getenv_opt "RECOLLECT_URL" with
  | Some u when String.trim u <> "" -> String.trim u
  | _ -> "http://127.0.0.1:7420"

let parse_host_port url =
  let stripped =
    if String.starts_with ~prefix:"http://" url then
      String.sub url 7 (String.length url - 7)
    else url
  in
  let authority =
    match String.index_opt stripped '/' with
    | Some i -> String.sub stripped 0 i
    | None -> stripped
  in
  match String.rindex_opt authority ':' with
  | Some i ->
      let host = String.sub authority 0 i in
      let port_s = String.sub authority (i + 1) (String.length authority - i - 1) in
      (match int_of_string_opt port_s with
      | Some port when port > 0 && port <= 65535 -> Ok (host, port)
      | _ -> Error (Storage_unavailable ("Invalid RECOLLECT_URL port: " ^ url)))
  | None -> Ok (authority, 80)

let rec write_all fd buf ofs len =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let read_all fd =
  let buf = Buffer.create 4096 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    match Unix.read fd tmp 0 (Bytes.length tmp) with
    | 0 -> Buffer.contents buf
    | n ->
        Buffer.add_subbytes buf tmp 0 n;
        loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()

let parse_http_response raw =
  let sep = "\r\n\r\n" in
  let sep_len = 4 in
  let raw_len = String.length raw in
  let rec find i =
    if i + sep_len > raw_len then None
    else if String.sub raw i sep_len = sep then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> Error (Storage_unavailable "Malformed HTTP response from Recollect")
  | Some idx ->
      let head = String.sub raw 0 idx in
      let body = String.sub raw (idx + sep_len) (raw_len - idx - sep_len) in
      let status_line =
        match String.index_opt head '\r' with
        | Some i -> String.sub head 0 i
        | None -> head
      in
      (match String.split_on_char ' ' status_line with
      | _ :: code_s :: _ -> (
          match int_of_string_opt code_s with
          | Some code -> Ok (code, body)
          | None -> Error (Storage_unavailable ("Invalid HTTP status: " ^ status_line)))
      | _ -> Error (Storage_unavailable ("Invalid HTTP status line: " ^ status_line)))

let http_request ~meth ~path ?body () =
  match parse_host_port (recollect_url ()) with
  | Error _ as e -> e
  | Ok (host, port) -> (
      try
        let addrs =
          Unix.getaddrinfo host (string_of_int port)
            [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
        in
        match addrs with
        | [] -> Error (Storage_unavailable ("Cannot resolve host: " ^ host))
        | ai :: _ ->
            let sock = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
            Fun.protect
              ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
              (fun () ->
                Unix.setsockopt sock Unix.TCP_NODELAY true;
                Unix.connect sock ai.ai_addr;
                let payload = Option.value body ~default:"" in
                let req =
                  match body with
                  | None ->
                      Printf.sprintf
                        "%s %s HTTP/1.1\r\nHost: %s:%d\r\nAccept: application/json\r\nConnection: close\r\n\r\n"
                        meth path host port
                  | Some _ ->
                      Printf.sprintf
                        "%s %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nAccept: application/json\r\nConnection: close\r\n\r\n%s"
                        meth path host port (String.length payload) payload
                in
                write_all sock (Bytes.of_string req) 0 (String.length req);
                parse_http_response (read_all sock))
      with Unix.Unix_error (err, fn, _) ->
        Error
          (Storage_unavailable
             (Printf.sprintf "Recollect %s failed: %s" fn (Unix.error_message err))))

let json_member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let json_string ?(default = "") key j =
  match json_member key j with Some (`String s) -> s | _ -> default

let json_int ?(default = 0) key j =
  match json_member key j with
  | Some (`Int n) -> n
  | Some (`Intlit s) -> Option.value (int_of_string_opt s) ~default
  | _ -> default

let json_bool ?(default = false) key j =
  match json_member key j with Some (`Bool b) -> b | _ -> default

let decode_receipt body =
  try
    let root = Yojson.Safe.from_string body in
    let obj = Option.value (json_member "receipt" root) ~default:root in
    Ok
      {
        lineage = json_string "lineage" obj;
        stream = json_string ~default:"default" "stream" obj;
        lsn = json_int "lsn" obj;
        rev = json_int "rev" obj;
        deduplicated = json_bool "deduplicated" obj;
      }
  with Yojson.Json_error msg ->
    Error (Storage_unavailable ("Invalid Recollect JSON receipt: " ^ msg))

let append_event ~request_id ~entity_type ~key ~valid_from_ms ?valid_to_ms
    ?(refs = []) ~payload () =
  if String.trim request_id = "" || String.trim key = "" then
    Error (Invalid_request "request_id and key must be non-empty")
  else
    let now_ms = int_of_float (Unix.gettimeofday () *. 1000.0) in
    let ref_json (r : evidence_ref) =
      `Assoc
        [
          ("edge_kind", `String r.edge_kind);
          ("target_stream", `String "default");
          ("target_type", `String r.target_type);
          ("target_key", `String r.target_key);
          ("target_rev", `Int r.target_rev);
        ]
    in
    let base_fields =
      [
        ("request_id", `String request_id);
        ("entity_type", `String entity_type);
        ("key", `String key);
        ("commit_ts_ms", `Int now_ms);
        ("valid_from_ms", `Int valid_from_ms);
        ("kind", `String "live");
        ("refs", `List (List.map ref_json refs));
        ("payload", `String payload);
      ]
    in
    let fields =
      match valid_to_ms with
      | None -> base_fields
      | Some vt -> ("valid_to_ms", `Int vt) :: base_fields
    in
    let body = Yojson.Safe.to_string (`Assoc fields) in
    match http_request ~meth:"POST" ~path:"/v1/append" ~body () with
    | Error _ as e -> e
    | Ok (code, resp_body) when code = 200 || code = 201 -> decode_receipt resp_body
    | Ok (409, resp_body) -> Error (Payload_conflict resp_body)
    | Ok (code, resp_body) ->
        Error
          (Storage_unavailable
             (Printf.sprintf "Recollect returned HTTP %d: %s" code resp_body))

(* --- Published Universal Functions --- *)

let%universal emit_sensor_reading :
    sensor_reading -> (append_receipt, recollect_error) result =
 fun q ->
  let payload = Printf.sprintf "%dC" q.temp_c in
  append_event ~request_id:q.request_id ~entity_type:"sensor.temp"
    ~key:q.sensor_id ~valid_from_ms:q.valid_from_ms ~payload ()
[@@description "Append a bitemporal temperature sensor observation to Recollect."]
[@@scope "events:write"]

let%universal record_decision :
    decision_event -> (append_receipt, recollect_error) result =
 fun q ->
  append_event ~request_id:q.request_id ~entity_type:"agent.decision"
    ~key:q.decision_id ~valid_from_ms:q.valid_from_ms ~refs:q.refs
    ~payload:q.verdict ()
[@@description "Record an agent decision with explicit causal evidence references."]
[@@scope "decisions:write"]
[@@agent]

let%universal correct_reading :
    reading_correction -> (append_receipt, recollect_error) result =
 fun q ->
  if q.valid_to_ms <= q.valid_from_ms then
    Error (Invalid_request "valid_to_ms must be strictly greater than valid_from_ms")
  else
    let payload = Printf.sprintf "%dC" q.corrected_temp_c in
    append_event ~request_id:q.request_id ~entity_type:"sensor.temp"
      ~key:q.sensor_id ~valid_from_ms:q.valid_from_ms
      ~valid_to_ms:q.valid_to_ms ~payload ()
[@@description "Append a partial-interval retroactive correction over [valid_from_ms, valid_to_ms)."]
[@@scope "events:write"]

let%universal reconstruct_truth :
    reconstruct_query -> (truth_snapshot, recollect_error) result =
 fun q ->
  if q.known_at < 0 then
    Error (Invalid_request "known_at must be non-negative")
  else
    let path =
      Printf.sprintf "/v1/reconstruct?known_at=%d&valid_at=%d" q.known_at q.valid_at
    in
    match http_request ~meth:"GET" ~path () with
    | Error _ as e -> e
    | Ok (200, body) -> (
        try
          let j = Yojson.Safe.from_string body in
          let decode_row item =
            {
              entity_type = json_string "entity_type" item;
              key = json_string "key" item;
              rev = json_int "rev" item;
              lsn = json_int "lsn" item;
              payload = json_string "payload" item;
            }
          in
          let decode_obs item =
            let status =
              match json_member "status" item with
              | Some (`String s) -> s
              | Some v -> Yojson.Safe.to_string v
              | None -> "unknown"
            in
            {
              decision_key = json_string "decision_key" item;
              edge_kind = json_string "edge_kind" item;
              target_type = json_string "target_type" item;
              target_key = json_string "target_key" item;
              status;
            }
          in
          let rows =
            match json_member "rows" j with
            | Some (`List xs) -> List.map decode_row xs
            | _ -> []
          in
          let evidence_observations =
            match json_member "evidence_observations" j with
            | Some (`List xs) -> List.map decode_obs xs
            | _ -> []
          in
          Ok
            {
              lineage = json_string "lineage" j;
              known_at = json_int ~default:q.known_at "known_at" j;
              valid_at = json_int ~default:q.valid_at "valid_at" j;
              canonical_hash = json_string "canonical_hash" j;
              rows;
              evidence_observations;
            }
        with Yojson.Json_error msg ->
          Error (Storage_unavailable ("Invalid Recollect reconstruct JSON: " ^ msg)))
    | Ok (code, resp_body) ->
        Error
          (Storage_unavailable
             (Printf.sprintf "Recollect reconstruct returned HTTP %d: %s" code resp_body))
[@@description "Reconstruct bitemporal relational truth and neutral evidence observations at (known_at, valid_at)."]
[@@scope "events:read"]
[@@agent]
