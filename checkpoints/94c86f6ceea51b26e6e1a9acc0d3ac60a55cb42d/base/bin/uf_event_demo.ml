(* Live end-to-end UF Event Producer demo, protocol checker, and throughput
   benchmark against a running recollectd server.
   Uses ONLY OCaml 5.5 stdlib + unix (zero external opam dependencies). *)

(* --- Minimal RFC-8259 JSON parser & encoder (stdlib only) --- *)

module Json = struct
  type t =
    | Null
    | Bool of bool
    | Int of int64
    | Float of float
    | String of string
    | Array of t list
    | Object of (string * t) list

  let escape_string (s : string) : string =
    let len = String.length s in
    let buf = Buffer.create (len + 8) in
    Buffer.add_char buf '"';
    for i = 0 to len - 1 do
      match s.[i] with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c
    done;
    Buffer.add_char buf '"';
    Buffer.contents buf

  let rec write_to_buf (buf : Buffer.t) = function
    | Null -> Buffer.add_string buf "null"
    | Bool true -> Buffer.add_string buf "true"
    | Bool false -> Buffer.add_string buf "false"
    | Int n -> Buffer.add_string buf (Int64.to_string n)
    | Float f -> Buffer.add_string buf (Printf.sprintf "%.17g" f)
    | String s -> Buffer.add_string buf (escape_string s)
    | Array xs ->
        Buffer.add_char buf '[';
        List.iteri
          (fun i v ->
            if i > 0 then Buffer.add_char buf ',';
            write_to_buf buf v)
          xs;
        Buffer.add_char buf ']'
    | Object kvs ->
        Buffer.add_char buf '{';
        List.iteri
          (fun i (k, v) ->
            if i > 0 then Buffer.add_char buf ',';
            Buffer.add_string buf (escape_string k);
            Buffer.add_char buf ':';
            write_to_buf buf v)
          kvs;
        Buffer.add_char buf '}'

  let to_string (v : t) : string =
    let buf = Buffer.create 128 in
    write_to_buf buf v;
    Buffer.contents buf

  type parser = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let skip_ws (p : parser) =
    while
      p.pos < p.len
      &&
      match p.src.[p.pos] with
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    do
      p.pos <- p.pos + 1
    done

  let fail_parse (p : parser) msg =
    Error (Printf.sprintf "JSON parse error at offset %d: %s" p.pos msg)

  let ( let* ) = Result.bind

  let parse_hex4 (p : parser) : (int, string) result =
    if p.pos + 4 > p.len then fail_parse p "truncated \\u escape"
    else
      let sub = String.sub p.src p.pos 4 in
      p.pos <- p.pos + 4;
      match int_of_string_opt ("0x" ^ sub) with
      | Some n -> Ok n
      | None -> fail_parse p ("invalid hex escape: " ^ sub)

  let add_utf8 (buf : Buffer.t) (cp : int) =
    if cp <= 0x7F then Buffer.add_char buf (Char.chr cp)
    else if cp <= 0x7FF then (
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp <= 0xFFFF then (
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))

  let parse_string_raw (p : parser) : (string, string) result =
    if p.pos >= p.len || p.src.[p.pos] <> '"' then fail_parse p "expected '\"'"
    else (
      p.pos <- p.pos + 1;
      let buf = Buffer.create 32 in
      let rec loop () =
        if p.pos >= p.len then fail_parse p "unterminated string"
        else
          let c = p.src.[p.pos] in
          p.pos <- p.pos + 1;
          match c with
          | '"' -> Ok (Buffer.contents buf)
          | '\\' ->
              if p.pos >= p.len then fail_parse p "unterminated escape"
              else
                let esc = p.src.[p.pos] in
                p.pos <- p.pos + 1;
                (match esc with
                | '"' ->
                    Buffer.add_char buf '"';
                    loop ()
                | '\\' ->
                    Buffer.add_char buf '\\';
                    loop ()
                | '/' ->
                    Buffer.add_char buf '/';
                    loop ()
                | 'b' ->
                    Buffer.add_char buf '\b';
                    loop ()
                | 'f' ->
                    Buffer.add_char buf '\012';
                    loop ()
                | 'n' ->
                    Buffer.add_char buf '\n';
                    loop ()
                | 'r' ->
                    Buffer.add_char buf '\r';
                    loop ()
                | 't' ->
                    Buffer.add_char buf '\t';
                    loop ()
                | 'u' ->
                    let* cp = parse_hex4 p in
                    add_utf8 buf cp;
                    loop ()
                | _ -> fail_parse p "invalid escape character")
          | _ ->
              Buffer.add_char buf c;
              loop ()
      in
      loop ())

  let parse_number (p : parser) : (t, string) result =
    let start = p.pos in
    let is_float = ref false in
    if p.pos < p.len && p.src.[p.pos] = '-' then p.pos <- p.pos + 1;
    let digits_start = p.pos in
    while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do
      p.pos <- p.pos + 1
    done;
    if p.pos = digits_start then fail_parse p "expected digit"
    else (
      if p.pos < p.len && p.src.[p.pos] = '.' then (
        is_float := true;
        p.pos <- p.pos + 1;
        while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do
          p.pos <- p.pos + 1
        done);
      if p.pos < p.len && (p.src.[p.pos] = 'e' || p.src.[p.pos] = 'E') then (
        is_float := true;
        p.pos <- p.pos + 1;
        if p.pos < p.len && (p.src.[p.pos] = '+' || p.src.[p.pos] = '-') then
          p.pos <- p.pos + 1;
        while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do
          p.pos <- p.pos + 1
        done);
      let s = String.sub p.src start (p.pos - start) in
      if !is_float then
        match float_of_string_opt s with
        | Some f -> Ok (Float f)
        | None -> fail_parse p ("invalid float: " ^ s)
      else
        match Int64.of_string_opt s with
        | Some n -> Ok (Int n)
        | None -> (
            match float_of_string_opt s with
            | Some f -> Ok (Float f)
            | None -> fail_parse p ("invalid int: " ^ s)))

  let expect_lit (p : parser) (lit : string) (v : t) : (t, string) result =
    let n = String.length lit in
    if p.pos + n <= p.len && String.sub p.src p.pos n = lit then (
      p.pos <- p.pos + n;
      Ok v)
    else fail_parse p ("expected " ^ lit)

  let rec parse_value (p : parser) : (t, string) result =
    skip_ws p;
    if p.pos >= p.len then fail_parse p "unexpected EOF"
    else
      match p.src.[p.pos] with
      | '"' ->
          let* s = parse_string_raw p in
          Ok (String s)
      | '{' -> parse_object p
      | '[' -> parse_array p
      | 't' -> expect_lit p "true" (Bool true)
      | 'f' -> expect_lit p "false" (Bool false)
      | 'n' -> expect_lit p "null" Null
      | '-' | '0' .. '9' -> parse_number p
      | c -> fail_parse p (Printf.sprintf "unexpected char %C" c)

  and parse_array (p : parser) : (t, string) result =
    p.pos <- p.pos + 1;
    skip_ws p;
    if p.pos < p.len && p.src.[p.pos] = ']' then (
      p.pos <- p.pos + 1;
      Ok (Array []))
    else
      let rec loop acc =
        let* v = parse_value p in
        skip_ws p;
        if p.pos >= p.len then fail_parse p "unterminated array"
        else
          match p.src.[p.pos] with
          | ',' ->
              p.pos <- p.pos + 1;
              loop (v :: acc)
          | ']' ->
              p.pos <- p.pos + 1;
              Ok (Array (List.rev (v :: acc)))
          | _ -> fail_parse p "expected ',' or ']'"
      in
      loop []

  and parse_object (p : parser) : (t, string) result =
    p.pos <- p.pos + 1;
    skip_ws p;
    if p.pos < p.len && p.src.[p.pos] = '}' then (
      p.pos <- p.pos + 1;
      Ok (Object []))
    else
      let rec loop acc =
        skip_ws p;
        let* k = parse_string_raw p in
        skip_ws p;
        if p.pos >= p.len || p.src.[p.pos] <> ':' then fail_parse p "expected ':'"
        else (
          p.pos <- p.pos + 1;
          let* v = parse_value p in
          skip_ws p;
          if p.pos >= p.len then fail_parse p "unterminated object"
          else
            match p.src.[p.pos] with
            | ',' ->
                p.pos <- p.pos + 1;
                loop ((k, v) :: acc)
            | '}' ->
                p.pos <- p.pos + 1;
                Ok (Object (List.rev ((k, v) :: acc)))
            | _ -> fail_parse p "expected ',' or '}'")
      in
      loop []

  let parse (src : string) : (t, string) result =
    let p = { src; len = String.length src; pos = 0 } in
    let* v = parse_value p in
    skip_ws p;
    if p.pos <> p.len then fail_parse p "trailing content" else Ok v

  let field (k : string) = function
    | Object kvs -> List.assoc_opt k kvs
    | _ -> None

  let field_any (keys : string list) (v : t) : t option =
    List.find_map (fun k -> field k v) keys

  let as_string = function String s -> Some s | _ -> None
  let as_bool = function Bool b -> Some b | _ -> None
  let as_list = function Array xs -> Some xs | _ -> None

  let as_int64 = function
    | Int n -> Some n
    | Float f -> Some (Int64.of_float f)
    | _ -> None
end

(* --- Minimal TCP HTTP/1.1 Client over Unix.socket --- *)

module Http = struct
  type endpoint = {
    host : string;
    port : int;
    base_url : string;
  }

  type response = {
    status : int;
    body : string;
  }

  let parse_url (raw : string) : (endpoint, string) result =
    let trimmed = String.trim raw in
    let without_slash =
      let n = String.length trimmed in
      if n > 0 && trimmed.[n - 1] = '/' then String.sub trimmed 0 (n - 1)
      else trimmed
    in
    if not (String.starts_with ~prefix:"http://" without_slash) then
      Error ("URL must start with http:// : " ^ raw)
    else
      let rest = String.sub without_slash 7 (String.length without_slash - 7) in
      let authority =
        match String.index_opt rest '/' with
        | Some i -> String.sub rest 0 i
        | None -> rest
      in
      let host, port_res =
        match String.rindex_opt authority ':' with
        | Some i ->
            let h = String.sub authority 0 i in
            let p_s =
              String.sub authority (i + 1) (String.length authority - i - 1)
            in
            (match int_of_string_opt p_s with
            | Some p when p > 0 && p <= 65535 -> (h, Ok p)
            | _ -> (h, Error ("Invalid port in URL: " ^ raw)))
        | None -> (authority, Ok 80)
      in
      if host = "" then Error ("Empty host in URL: " ^ raw)
      else
        match port_res with
        | Error _ as e -> e
        | Ok port -> Ok { host; port; base_url = Printf.sprintf "http://%s:%d" host port }

  let rec write_all (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) =
    if len > 0 then
      match Unix.write fd buf ofs len with
      | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
      | n -> write_all fd buf (ofs + n) (len - n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

  let rec read_some (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) =
    try Unix.read fd buf ofs len
    with Unix.Unix_error (Unix.EINTR, _, _) -> read_some fd buf ofs len

  let find_substring ~(needle : string) ~(haystack : string) (start : int) : int option =
    let nlen = String.length needle in
    let hlen = String.length haystack in
    let limit = hlen - nlen in
    let rec loop i =
      if i > limit then None
      else
        let rec eq j =
          if j = nlen then true
          else if haystack.[i + j] = needle.[j] then eq (j + 1)
          else false
        in
        if eq 0 then Some i else loop (i + 1)
    in
    if nlen = 0 then Some start else loop start

  let parse_headers (head : string) : (int * (string * string) list, string) result =
    let lines = String.split_on_char '\n' head in
    match lines with
    | [] -> Error "empty HTTP response"
    | status_raw :: hdr_lines -> (
        let status_line = String.trim status_raw in
        let status_res =
          match String.split_on_char ' ' status_line with
          | _ :: code_s :: _ -> (
              match int_of_string_opt code_s with
              | Some c -> Ok c
              | None -> Error ("invalid HTTP status code: " ^ status_line))
          | _ -> Error ("malformed HTTP status line: " ^ status_line)
        in
        match status_res with
        | Error _ as e -> e
        | Ok status ->
            let headers =
              List.filter_map
                (fun line ->
                  let l = String.trim line in
                  if l = "" then None
                  else
                    match String.index_opt l ':' with
                    | None -> None
                    | Some i ->
                        let k = String.lowercase_ascii (String.trim (String.sub l 0 i)) in
                        let v =
                          String.trim (String.sub l (i + 1) (String.length l - i - 1))
                        in
                        Some (k, v))
                hdr_lines
            in
            Ok (status, headers))

  let decode_chunked (raw : string) : (string, string) result =
    let len = String.length raw in
    let out = Buffer.create len in
    let rec loop pos =
      match find_substring ~needle:"\r\n" ~haystack:raw pos with
      | None -> Error "malformed chunked response (missing chunk size CRLF)"
      | Some crlf ->
          let size_line = String.trim (String.sub raw pos (crlf - pos)) in
          let size_hex =
            match String.index_opt size_line ';' with
            | Some i -> String.trim (String.sub size_line 0 i)
            | None -> size_line
          in
          (match int_of_string_opt ("0x" ^ size_hex) with
          | None -> Error ("invalid chunk size: " ^ size_hex)
          | Some 0 -> Ok (Buffer.contents out)
          | Some sz ->
              let data_start = crlf + 2 in
              if data_start + sz + 2 > len then Error "truncated chunk payload"
              else (
                Buffer.add_substring out raw data_start sz;
                loop (data_start + sz + 2)))
    in
    loop 0

  let read_response (fd : Unix.file_descr) : (response, string) result =
    let buf = Buffer.create 4096 in
    let tmp = Bytes.create 8192 in
    let rec read_until_headers () =
      let cur = Buffer.contents buf in
      match find_substring ~needle:"\r\n\r\n" ~haystack:cur 0 with
      | Some idx -> Ok (cur, idx)
      | None -> (
          let n = read_some fd tmp 0 (Bytes.length tmp) in
          if n = 0 then Error "connection closed before HTTP headers completed"
          else (
            Buffer.add_subbytes buf tmp 0 n;
            read_until_headers ()))
    in
    match read_until_headers () with
    | Error _ as e -> e
    | Ok (initial, hdr_end) -> (
        let head = String.sub initial 0 hdr_end in
        let body_start = hdr_end + 4 in
        let body_buf = Buffer.create 4096 in
        if body_start < String.length initial then
          Buffer.add_substring body_buf initial body_start
            (String.length initial - body_start);
        match parse_headers head with
        | Error _ as e -> e
        | Ok (status, headers) -> (
            let read_to_eof () =
              let rec loop () =
                let n = read_some fd tmp 0 (Bytes.length tmp) in
                if n = 0 then ()
                else (
                  Buffer.add_subbytes body_buf tmp 0 n;
                  loop ())
              in
              loop ()
            in
            let is_chunked =
              match List.assoc_opt "transfer-encoding" headers with
              | Some te ->
                  let l = String.lowercase_ascii te in
                  Option.is_some (find_substring ~needle:"chunked" ~haystack:l 0)
              | None -> false
            in
            if is_chunked then (
              read_to_eof ();
              match decode_chunked (Buffer.contents body_buf) with
              | Ok body -> Ok { status; body }
              | Error _ as e -> e)
            else
              match List.assoc_opt "content-length" headers with
              | Some cl_s -> (
                  match int_of_string_opt (String.trim cl_s) with
                  | None -> Error ("invalid Content-Length: " ^ cl_s)
                  | Some expected ->
                      let rec read_exact () =
                        let rem = expected - Buffer.length body_buf in
                        if rem <= 0 then Ok ()
                        else
                          let want = Int.min rem (Bytes.length tmp) in
                          let n = read_some fd tmp 0 want in
                          if n = 0 then
                            Error
                              (Printf.sprintf
                                 "truncated HTTP body: expected %d bytes, got %d"
                                 expected (Buffer.length body_buf))
                          else (
                            Buffer.add_subbytes body_buf tmp 0 n;
                            read_exact ())
                      in
                      match read_exact () with
                      | Error _ as e -> e
                      | Ok () ->
                          let raw = Buffer.contents body_buf in
                          let body =
                            if String.length raw > expected then
                              String.sub raw 0 expected
                            else raw
                          in
                          Ok { status; body })
              | None ->
                  read_to_eof ();
                  Ok { status; body = Buffer.contents body_buf }))

  let request (ep : endpoint) ~(meth : string) ~(path : string) ?(body : string option) () :
      (response, string) result =
    try
      let addrs =
        Unix.getaddrinfo ep.host (string_of_int ep.port)
          [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
      in
      match addrs with
      | [] -> Error (Printf.sprintf "DNS lookup returned no addresses for %s:%d" ep.host ep.port)
      | ai :: _ ->
          let sock = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
          Fun.protect
            ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
            (fun () ->
              Unix.setsockopt sock Unix.TCP_NODELAY true;
              Unix.setsockopt_float sock Unix.SO_RCVTIMEO 30.0;
              Unix.setsockopt_float sock Unix.SO_SNDTIMEO 30.0;
              let rec connect_eintr () =
                try Unix.connect sock ai.ai_addr
                with Unix.Unix_error (Unix.EINTR, _, _) -> connect_eintr ()
              in
              connect_eintr ();
              let req =
                match body with
                | None ->
                    Printf.sprintf
                      "%s %s HTTP/1.1\r\nHost: %s:%d\r\nAccept: application/json\r\nConnection: close\r\n\r\n"
                      meth path ep.host ep.port
                | Some payload ->
                    Printf.sprintf
                      "%s %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nAccept: application/json\r\nConnection: close\r\n\r\n%s"
                      meth path ep.host ep.port (String.length payload) payload
              in
              write_all sock (Bytes.of_string req) 0 (String.length req);
              read_response sock)
    with Unix.Unix_error (err, fn, _) ->
      Error (Printf.sprintf "TCP %s(%s:%d): %s" fn ep.host ep.port (Unix.error_message err))

  let http_get (ep : endpoint) (path : string) : (response, string) result =
    request ep ~meth:"GET" ~path ()

  let http_post_json (ep : endpoint) (path : string) (json_body : string) :
      (response, string) result =
    request ep ~meth:"POST" ~path ~body:json_body ()
end

(* --- Assertions & Domain Helpers --- *)

let failf fmt =
  Printf.ksprintf
    (fun msg ->
      Printf.eprintf "\n[FAIL] %s\n%!" msg;
      exit 1)
    fmt

let assert_cond cond msg = if not cond then failf "%s" msg

let must_ok label = function
  | Ok v -> v
  | Error msg -> failf "%s: %s" label msg

let parse_json_body label (resp : Http.response) : Json.t =
  match Json.parse resp.body with
  | Ok j -> j
  | Error err ->
      failf "%s: invalid JSON (%s), raw body=%S" label err resp.body

let contains_ci ~(needle : string) ~(haystack : string) : bool =
  let n = String.lowercase_ascii needle in
  let h = String.lowercase_ascii haystack in
  Option.is_some (Http.find_substring ~needle:n ~haystack:h 0)

let req_field_string label key obj =
  match Option.bind (Json.field key obj) Json.as_string with
  | Some s -> s
  | None -> failf "%s: missing string field %S in %s" label key (Json.to_string obj)

let req_field_int64 label key obj =
  match Option.bind (Json.field key obj) Json.as_int64 with
  | Some n -> n
  | None -> failf "%s: missing integer field %S in %s" label key (Json.to_string obj)

let req_field_bool label key obj =
  match Option.bind (Json.field key obj) Json.as_bool with
  | Some b -> b
  | None -> failf "%s: missing boolean field %S in %s" label key (Json.to_string obj)

let unwrap_receipt (j : Json.t) : Json.t =
  match Json.field "receipt" j with Some r -> r | None -> j

let make_ref_json ~edge_kind ~target_type ~target_key ~target_rev : Json.t =
  Json.Object
    [
      ("edge_kind", Json.String edge_kind);
      ("target_type", Json.String target_type);
      ("target_key", Json.String target_key);
      ("target_rev", Json.Int target_rev);
    ]

let make_append_json ~request_id ~entity_type ~key ~valid_from_ms ?valid_to_ms
    ~commit_ts_ms ?(refs = []) ~payload () : Json.t =
  let fields =
    [
      ("request_id", Json.String request_id);
      ("entity_type", Json.String entity_type);
      ("key", Json.String key);
      ("valid_from_ms", Json.Int valid_from_ms);
      ("commit_ts_ms", Json.Int commit_ts_ms);
      ("kind", Json.String "live");
      ("refs", Json.Array refs);
      ("payload", Json.String payload);
    ]
  in
  let fields =
    match valid_to_ms with
    | None -> fields
    | Some vt -> ("valid_to_ms", Json.Int vt) :: fields
  in
  Json.Object fields

let find_row (rows : Json.t list) ~(entity_type : string) ~(key : string) : Json.t option =
  List.find_opt
    (fun r ->
      let et =
        Option.bind (Json.field_any [ "entity_type"; "type" ] r) Json.as_string
      in
      let k = Option.bind (Json.field "key" r) Json.as_string in
      et = Some entity_type && k = Some key)
    rows

let extract_frame_list label (j : Json.t) : Json.t list =
  match j with
  | Json.Array xs -> xs
  | Json.Object _ -> (
      match Option.bind (Json.field_any [ "frames"; "revisions"; "records"; "history"; "items" ] j) Json.as_list with
      | Some xs -> xs
      | None -> failf "%s: expected frame array in %s" label (Json.to_string j))
  | _ -> failf "%s: expected array or object, got %s" label (Json.to_string j)

(* --- 5-Stage Live Demo --- *)

let stage1_health (ep : Http.endpoint) =
  Printf.printf "\n[Stage 1] Health & Lineage Check (GET /health)\n%!";
  let resp = must_ok "GET /health" (Http.http_get ep "/health") in
  assert_cond (resp.status = 200)
    (Printf.sprintf "GET /health expected HTTP 200, got %d (%s)" resp.status resp.body);
  let j = parse_json_body "GET /health" resp in
  let lineage = req_field_string "GET /health" "lineage" j in
  let committed_lsn = req_field_int64 "GET /health" "committed_lsn" j in
  assert_cond (String.length lineage > 0) "lineage must be non-empty";
  assert_cond (committed_lsn >= 0L) "committed_lsn must be non-negative";
  let disk_bytes =
    Option.value (Option.bind (Json.field "disk_bytes" j) Json.as_int64) ~default:0L
  in
  Printf.printf "  lineage       : %s\n" lineage;
  Printf.printf "  committed_lsn : %Ld\n" committed_lsn;
  Printf.printf "  disk_bytes    : %Ld\n" disk_bytes;
  Printf.printf "  [PASS] server live and healthy\n%!";
  (lineage, committed_lsn)

let post_append ep label body_json =
  let resp = must_ok label (Http.http_post_json ep "/v1/append" (Json.to_string body_json)) in
  assert_cond (resp.status = 200 || resp.status = 201)
    (Printf.sprintf "%s expected HTTP 200/201, got %d (%s)" label resp.status resp.body);
  let j = parse_json_body label resp in
  let rcpt = unwrap_receipt j in
  let lsn = req_field_int64 label "lsn" rcpt in
  let rev = req_field_int64 label "rev" rcpt in
  let dedup = Option.value (Option.bind (Json.field "deduplicated" rcpt) Json.as_bool) ~default:false in
  (lsn, rev, dedup)

let query_reconstruct ep ~known_at ~valid_at =
  let path = Printf.sprintf "/v1/reconstruct?known_at=%Ld&valid_at=%Ld" known_at valid_at in
  let resp = must_ok ("GET " ^ path) (Http.http_get ep path) in
  assert_cond (resp.status = 200)
    (Printf.sprintf "GET %s expected HTTP 200, got %d (%s)" path resp.status resp.body);
  let j = parse_json_body ("GET " ^ path) resp in
  let rows =
    match Option.bind (Json.field "rows" j) Json.as_list with
    | Some xs -> xs
    | None -> failf "GET %s missing rows array: %s" path resp.body
  in
  let observations =
    match Option.bind (Json.field "evidence_observations" j) Json.as_list with
    | Some xs -> xs
    | None -> failf "GET %s missing evidence_observations array: %s" path resp.body
  in
  let hash =
    Option.value (Option.bind (Json.field "canonical_hash" j) Json.as_string) ~default:""
  in
  (rows, observations, hash)

let stage2_bitemporal (ep : Http.endpoint) =
  Printf.printf "\n[Stage 2] Bitemporal Decision-Memory Scenario (POST /v1/append + GET /v1/reconstruct)\n%!";
  let temp1_json =
    make_append_json ~request_id:"req-temp-1" ~entity_type:"sensor.temp" ~key:"4"
      ~valid_from_ms:900L ~commit_ts_ms:901L ~payload:"42C" ()
  in
  let lsn_temp, rev_temp, _ = post_append ep "append req-temp-1" temp1_json in
  Printf.printf "  appended sensor.temp#4    @ valid=[900, +inf) payload=42C     -> LSN=%Ld rev=%Ld\n"
    lsn_temp rev_temp;

  let dec_json =
    make_append_json ~request_id:"req-dec-1" ~entity_type:"agent.decision" ~key:"9"
      ~valid_from_ms:902L ~commit_ts_ms:902L
      ~refs:
        [
          make_ref_json ~edge_kind:"justified_by" ~target_type:"sensor.temp"
            ~target_key:"4" ~target_rev:rev_temp;
        ]
      ~payload:"APPROVE" ()
  in
  let lsn_dec, rev_dec, _ = post_append ep "append req-dec-1" dec_json in
  Printf.printf "  appended agent.decision#9 @ valid=[902, +inf) payload=APPROVE -> LSN=%Ld rev=%Ld (cites sensor.temp#4@r%Ld)\n"
    lsn_dec rev_dec rev_temp;

  let fix_json =
    make_append_json ~request_id:"req-temp-fix" ~entity_type:"sensor.temp" ~key:"4"
      ~valid_from_ms:905L ~valid_to_ms:910L ~commit_ts_ms:910L ~payload:"96C" ()
  in
  let lsn_fix, rev_fix, _ = post_append ep "append req-temp-fix" fix_json in
  Printf.printf "  appended sensor.temp#4    @ valid=[905, 910)  payload=96C     -> LSN=%Ld rev=%Ld (partial-interval fix)\n"
    lsn_fix rev_fix;

  (* Query 1: Agent's original view at (known_at=LSN_dec, valid_at=907) *)
  let rows1, obs1, hash1 = query_reconstruct ep ~known_at:lsn_dec ~valid_at:907L in
  let temp_row1 =
    match find_row rows1 ~entity_type:"sensor.temp" ~key:"4" with
    | Some r -> r
    | None -> failf "reconstruct(known=%Ld, valid=907) missing sensor.temp#4" lsn_dec
  in
  let p1 = req_field_string "reconstruct(LSN_dec,907)" "payload" temp_row1 in
  assert_cond (p1 = "42C")
    (Printf.sprintf "expected agent view sensor.temp#4 = 42C at (LSN %Ld, 907), got %S" lsn_dec p1);
  assert_cond (obs1 = [])
    (Printf.sprintf "expected no evidence_observations at LSN %Ld, got %d" lsn_dec (List.length obs1));
  Printf.printf "  reconstruct(known=%Ld, valid=907) -> sensor.temp#4=%s, evidence_alerts=%d, hash=%s\n"
    lsn_dec p1 (List.length obs1) (if String.length hash1 >= 12 then String.sub hash1 0 12 else hash1);

  (* Query 2: Corrected view at (known_at=LSN_fix, valid_at=907) *)
  let rows2, obs2, hash2 = query_reconstruct ep ~known_at:lsn_fix ~valid_at:907L in
  let temp_row2 =
    match find_row rows2 ~entity_type:"sensor.temp" ~key:"4" with
    | Some r -> r
    | None -> failf "reconstruct(known=%Ld, valid=907) missing sensor.temp#4" lsn_fix
  in
  let p2 = req_field_string "reconstruct(LSN_fix,907)" "payload" temp_row2 in
  assert_cond (p2 = "96C")
    (Printf.sprintf "expected corrected sensor.temp#4 = 96C at (LSN %Ld, 907), got %S" lsn_fix p2);
  let has_changed_obs =
    List.exists
      (fun o ->
        let s = Json.to_string o in
        contains_ci ~needle:"changed" ~haystack:s
        && Option.bind (Json.field "decision_key" o) Json.as_string = Some "9"
        && Option.bind (Json.field "target_key" o) Json.as_string = Some "4")
      obs2
  in
  assert_cond has_changed_obs
    (Printf.sprintf "expected Changed evidence_observation for decision#9->temp#4 at (LSN %Ld, 907), got %s"
       lsn_fix (Json.to_string (Json.Array obs2)));
  Printf.printf "  reconstruct(known=%Ld, valid=907) -> sensor.temp#4=%s, evidence_alerts=%d (Changed!), hash=%s\n"
    lsn_fix p2 (List.length obs2) (if String.length hash2 >= 12 then String.sub hash2 0 12 else hash2);

  (* Query 3: Outside partial-interval correction at (known_at=LSN_fix, valid_at=912) *)
  let rows3, obs3, hash3 = query_reconstruct ep ~known_at:lsn_fix ~valid_at:912L in
  let temp_row3 =
    match find_row rows3 ~entity_type:"sensor.temp" ~key:"4" with
    | Some r -> r
    | None -> failf "reconstruct(known=%Ld, valid=912) missing sensor.temp#4" lsn_fix
  in
  let p3 = req_field_string "reconstruct(LSN_fix,912)" "payload" temp_row3 in
  assert_cond (p3 = "42C")
    (Printf.sprintf "expected post-interval sensor.temp#4 = 42C at (LSN %Ld, 912), got %S" lsn_fix p3);
  Printf.printf "  reconstruct(known=%Ld, valid=912) -> sensor.temp#4=%s, evidence_alerts=%d (outside [905,910)), hash=%s\n"
    lsn_fix p3 (List.length obs3) (if String.length hash3 >= 12 then String.sub hash3 0 12 else hash3);
  Printf.printf "  [PASS] bitemporal audit, partial-interval correction & neutral evidence observation verified\n%!";
  (temp1_json, lsn_temp)

let stage3_retry_protocol (ep : Http.endpoint) (temp1_json : Json.t) (lsn_temp : int64) =
  Printf.printf "\n[Stage 3] Idempotent Retry & Payload Conflict Check (POST /v1/append)\n%!";
  (* 3a. Identical retry of req-temp-1 *)
  let resp_dedup =
    must_ok "idempotent retry req-temp-1"
      (Http.http_post_json ep "/v1/append" (Json.to_string temp1_json))
  in
  assert_cond (resp_dedup.status = 200)
    (Printf.sprintf "identical retry expected HTTP 200, got %d (%s)" resp_dedup.status resp_dedup.body);
  let j_dedup = parse_json_body "idempotent retry" resp_dedup in
  let rcpt_dedup = unwrap_receipt j_dedup in
  let dedup_flag = req_field_bool "idempotent retry" "deduplicated" rcpt_dedup in
  let dedup_lsn = req_field_int64 "idempotent retry" "lsn" rcpt_dedup in
  assert_cond dedup_flag
    (Printf.sprintf "identical retry expected deduplicated=true, got %s" resp_dedup.body);
  assert_cond (dedup_lsn = lsn_temp)
    (Printf.sprintf "identical retry expected original lsn=%Ld, got %Ld" lsn_temp dedup_lsn);
  Printf.printf "  identical retry req-temp-1 -> HTTP %d, deduplicated=true, lsn=%Ld\n"
    resp_dedup.status dedup_lsn;

  (* 3b. Conflicting payload under same req-temp-1 *)
  let conflict_json =
    make_append_json ~request_id:"req-temp-1" ~entity_type:"sensor.temp" ~key:"4"
      ~valid_from_ms:900L ~commit_ts_ms:901L ~payload:"999C-CONFLICT" ()
  in
  let resp_conflict =
    must_ok "conflict retry req-temp-1"
      (Http.http_post_json ep "/v1/append" (Json.to_string conflict_json))
  in
  assert_cond (resp_conflict.status = 409)
    (Printf.sprintf "payload conflict expected HTTP 409, got %d (%s)"
       resp_conflict.status resp_conflict.body);
  assert_cond (contains_ci ~needle:"rejected" ~haystack:resp_conflict.body)
    (Printf.sprintf "payload conflict expected 'rejected' in body, got %S" resp_conflict.body);
  Printf.printf "  conflicting retry req-temp-1 -> HTTP %d (%s)\n"
    resp_conflict.status (String.trim resp_conflict.body);
  Printf.printf "  [PASS] retry identity deduplication (200) and conflict rejection (409) verified\n%!"

type batch_wire_shape =
  | Wrapped_records
  | Raw_array
  | Wrapped_events

let encode_batch (shape : batch_wire_shape) (items : Json.t list) : string =
  let arr = Json.Array items in
  match shape with
  | Wrapped_records -> Json.to_string (Json.Object [ ("records", arr) ])
  | Raw_array -> Json.to_string arr
  | Wrapped_events -> Json.to_string (Json.Object [ ("events", arr) ])

let stage4_burst (ep : Http.endpoint) ~(count : int) ~(batch_size : int) =
  Printf.printf "\n[Stage 4] High-Speed UF Event Burst (POST /v1/append-batch: %d events, batch_size=%d)\n%!"
    count batch_size;
  let run_tag = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
  let entity_types = [| "uf.sensor"; "uf.order"; "uf.audit"; "uf.decision" |] in
  let wire_shape = ref Wrapped_records in
  let probed = ref false in

  let send_batch (items : Json.t list) =
    let post_shape sh =
      Http.http_post_json ep "/v1/append-batch" (encode_batch sh items)
    in
    if !probed then
      let resp = must_ok "POST /v1/append-batch" (post_shape !wire_shape) in
      (resp, List.length items)
    else (
      probed := true;
      let resp1 = must_ok "POST /v1/append-batch" (post_shape Wrapped_records) in
      if resp1.status = 200 || resp1.status = 201 then (
        wire_shape := Wrapped_records;
        (resp1, List.length items))
      else if resp1.status = 400 then (
        let resp2 = must_ok "POST /v1/append-batch (array)" (post_shape Raw_array) in
        if resp2.status = 200 || resp2.status = 201 then (
          wire_shape := Raw_array;
          (resp2, List.length items))
        else (
          let resp3 = must_ok "POST /v1/append-batch (events)" (post_shape Wrapped_events) in
          wire_shape := Wrapped_events;
          (resp3, List.length items)))
      else (resp1, List.length items))
  in

  let make_event i =
    let et = entity_types.(i land 3) in
    let key = Printf.sprintf "k-%d" (i land 63) in
    let req_id = Printf.sprintf "uf-burst-%Ld-%d" run_tag i in
    let ts = Int64.add 10000L (Int64.of_int i) in
    let payload = Printf.sprintf "{\"op\":\"uf.emit\",\"seq\":%d,\"val\":%d}" i (20 + (i mod 80)) in
    make_append_json ~request_id:req_id ~entity_type:et ~key
      ~valid_from_ms:ts ~commit_ts_ms:ts ~payload ()
  in

  let t0 = Unix.gettimeofday () in
  let sent = ref 0 in
  let batches = ref 0 in
  while !sent < count do
    let n = Int.min batch_size (count - !sent) in
    let start_i = !sent in
    let items = List.init n (fun offset -> make_event (start_i + offset)) in
    let resp, batch_n = send_batch items in
    assert_cond (resp.status = 200 || resp.status = 201)
      (Printf.sprintf "POST /v1/append-batch failed with HTTP %d: %s" resp.status resp.body);
    let bj = parse_json_body "POST /v1/append-batch" resp in
    let rejected_n =
      Option.value (Option.bind (Json.field "rejected" bj) Json.as_int64) ~default:0L
    in
    assert_cond (rejected_n = 0L)
      (Printf.sprintf "unexpected rejected record in batch %d: %s" !batches resp.body);
    sent := !sent + batch_n;
    incr batches
  done;
  let elapsed = Float.max 1e-6 (Unix.gettimeofday () -. t0) in
  let events_per_sec = Float.of_int count /. elapsed in
  let avg_ms_per_batch = (elapsed *. 1000.0) /. Float.of_int (Int.max 1 !batches) in

  let health_resp = must_ok "GET /health (post-burst)" (Http.http_get ep "/health") in
  assert_cond (health_resp.status = 200) "post-burst GET /health failed";
  let hj = parse_json_body "post-burst /health" health_resp in
  let final_lsn = req_field_int64 "post-burst /health" "committed_lsn" hj in
  let disk_bytes =
    Option.value (Option.bind (Json.field "disk_bytes" hj) Json.as_int64) ~default:0L
  in
  Printf.printf "  events committed : %d across %d fsynced batches\n" count !batches;
  Printf.printf "  elapsed          : %.3f s (%.1f ms)\n" elapsed (elapsed *. 1000.0);
  Printf.printf "  throughput       : %.0f events/sec\n" events_per_sec;
  Printf.printf "  avg latency      : %.2f ms/batch\n" avg_ms_per_batch;
  Printf.printf "  final_lsn        : %Ld\n" final_lsn;
  Printf.printf "  disk_bytes       : %Ld bytes\n" disk_bytes;
  Printf.printf "  [PASS] durable batched burst committed over live TCP\n%!"

let stage5_query_replay_verify (ep : Http.endpoint) =
  Printf.printf "\n[Stage 5] Live Query, Replay & Full Disk CRC Verification\n%!";
  (* 5a. Point entity lookup *)
  let ent_resp =
    must_ok "GET /v1/entity" (Http.http_get ep "/v1/entity?type=sensor.temp&key=4")
  in
  assert_cond (ent_resp.status = 200)
    (Printf.sprintf "GET /v1/entity expected HTTP 200, got %d (%s)" ent_resp.status ent_resp.body);
  let ent_raw = parse_json_body "GET /v1/entity" ent_resp in
  let ent =
    Option.value (Json.field_any [ "frame"; "entity"; "record" ] ent_raw) ~default:ent_raw
  in
  let ent_payload = req_field_string "GET /v1/entity" "payload" ent in
  let ent_rev = req_field_int64 "GET /v1/entity" "rev" ent in
  assert_cond (ent_payload = "96C")
    (Printf.sprintf "GET /v1/entity sensor.temp#4 expected latest payload 96C, got %S" ent_payload);
  Printf.printf "  GET /v1/entity?type=sensor.temp&key=4         -> rev=%Ld payload=%s\n"
    ent_rev ent_payload;

  (* 5b. Backward history walk *)
  let hist_resp =
    must_ok "GET /v1/history"
      (Http.http_get ep "/v1/history?type=sensor.temp&key=4&limit=5")
  in
  assert_cond (hist_resp.status = 200)
    (Printf.sprintf "GET /v1/history expected HTTP 200, got %d (%s)" hist_resp.status hist_resp.body);
  let hist_frames = extract_frame_list "GET /v1/history" (parse_json_body "GET /v1/history" hist_resp) in
  assert_cond (List.length hist_frames >= 2)
    (Printf.sprintf "GET /v1/history expected >= 2 frames for sensor.temp#4, got %d"
       (List.length hist_frames));
  let newest_p = req_field_string "history[0]" "payload" (List.nth hist_frames 0) in
  let older_p = req_field_string "history[1]" "payload" (List.nth hist_frames 1) in
  assert_cond (newest_p = "96C" && older_p = "42C")
    (Printf.sprintf "GET /v1/history expected [96C; 42C], got [%S; %S]" newest_p older_p);
  Printf.printf "  GET /v1/history?type=sensor.temp&key=4&limit=5 -> %d revisions (newest=%s -> prev=%s)\n"
    (List.length hist_frames) newest_p older_p;

  (* 5c. Ordered committed replay *)
  let rep_resp =
    must_ok "GET /v1/replay" (Http.http_get ep "/v1/replay?after_lsn=0&limit=5")
  in
  assert_cond (rep_resp.status = 200)
    (Printf.sprintf "GET /v1/replay expected HTTP 200, got %d (%s)" rep_resp.status rep_resp.body);
  let rep_frames = extract_frame_list "GET /v1/replay" (parse_json_body "GET /v1/replay" rep_resp) in
  assert_cond (List.length rep_frames >= 3)
    (Printf.sprintf "GET /v1/replay expected >= 3 frames, got %d" (List.length rep_frames));
  let rec check_ascending prev = function
    | [] -> ()
    | f :: rest ->
        let lsn = req_field_int64 "replay frame" "lsn" f in
        assert_cond (lsn > prev)
          (Printf.sprintf "replay LSNs not strictly ascending: %Ld after %Ld" lsn prev);
        check_ascending lsn rest
  in
  check_ascending 0L rep_frames;
  Printf.printf "  GET /v1/replay?after_lsn=0&limit=5            -> %d frames in ascending LSN order\n"
    (List.length rep_frames);

  (* 5d. Full on-disk CRC32C + BLAKE2B-256 verification *)
  let ver_resp = must_ok "GET /v1/verify" (Http.http_get ep "/v1/verify") in
  assert_cond (ver_resp.status = 200)
    (Printf.sprintf "GET /v1/verify expected HTTP 200, got %d (%s)" ver_resp.status ver_resp.body);
  let ver_j = parse_json_body "GET /v1/verify" ver_resp in
  let ok_flag = req_field_bool "GET /v1/verify" "ok" ver_j in
  assert_cond ok_flag (Printf.sprintf "GET /v1/verify reported ok=false: %s" ver_resp.body);
  let digest =
    match
      Option.bind
        (Json.field_any [ "digest_hex"; "blake2b_256"; "blake2b_256_hex"; "digest"; "hash" ] ver_j)
        Json.as_string
    with
    | Some d when String.length d > 0 -> d
    | _ -> failf "GET /v1/verify missing BLAKE2B-256 digest in %s" ver_resp.body
  in
  let rec_count =
    Option.value (Option.bind (Json.field_any [ "record_count"; "records" ] ver_j) Json.as_int64)
      ~default:0L
  in
  let last_lsn =
    Option.value (Option.bind (Json.field_any [ "last_lsn"; "committed_lsn" ] ver_j) Json.as_int64)
      ~default:0L
  in
  Printf.printf "  GET /v1/verify                                -> ok=true, records=%Ld, last_lsn=%Ld\n"
    rec_count last_lsn;
  Printf.printf "  BLAKE2B-256 disk digest                       : %s\n" digest;
  Printf.printf "  [PASS] live query, history, replay & full disk CRC verification passed\n%!"

(* --- CLI Entry Point --- *)

let parse_args () =
  let url = ref "http://127.0.0.1:7420" in
  let count = ref 10000 in
  let batch_size = ref 500 in
  let specs =
    [
      ("--url", Arg.Set_string url, " Base URL of recollectd (default: http://127.0.0.1:7420)");
      ("--count", Arg.Set_int count, " Total UF events to stream in Stage 4 (default: 10000)");
      ("--batch-size", Arg.Set_int batch_size, " Events per /v1/append-batch call (default: 500)");
    ]
  in
  let usage =
    "Usage: uf_event_demo [--url http://127.0.0.1:7420] [--count 10000] [--batch-size 500]"
  in
  Arg.parse specs (fun arg -> failf "Unexpected positional argument: %s" arg) usage;
  if !count <= 0 then failf "--count must be > 0 (got %d)" !count;
  if !batch_size <= 0 then failf "--batch-size must be > 0 (got %d)" !batch_size;
  let ep = must_ok "parse --url" (Http.parse_url !url) in
  (ep, !count, !batch_size)

let () =
  let ep, count, batch_size = parse_args () in
  Printf.printf "======================================================================\n";
  Printf.printf "  UF Event Producer -> Recollect (UFS) Live Demo & Benchmark\n";
  Printf.printf "  target=%s  burst=%d events  batch_size=%d\n" ep.base_url count batch_size;
  Printf.printf "======================================================================\n%!";
  let _lineage, _init_lsn = stage1_health ep in
  let temp1_json, lsn_temp = stage2_bitemporal ep in
  stage3_retry_protocol ep temp1_json lsn_temp;
  stage4_burst ep ~count ~batch_size;
  stage5_query_replay_verify ep;
  Printf.printf "\nALL 5 STAGES PASSED.\n%!"
