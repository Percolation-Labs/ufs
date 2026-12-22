(* Raw TCP HTTP/1.1 I/O: request reading, response writing, per-client handling. *)

open Http_types
open Http_json
open Http_response

let rec write_all_bytes fd buf off len =
  if len <= 0 then ()
  else
    match Unix.write fd buf off len with
    | n when n > 0 -> write_all_bytes fd buf (off + n) (len - n)
    | _ -> ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all_bytes fd buf off len

let write_all fd s =
  write_all_bytes fd (Bytes.unsafe_of_string s) 0 (String.length s)

let send_response fd (resp : response) =
  let header =
    Printf.sprintf
      "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
      resp.status resp.reason resp.content_type (String.length resp.body)
  in
  write_all fd header;
  if resp.body <> "" then write_all fd resp.body

let find_header_end s =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if
      s.[i] = '\r'
      && s.[i + 1] = '\n'
      && s.[i + 2] = '\r'
      && s.[i + 3] = '\n'
    then Some i
    else loop (i + 1)
  in
  loop 0

let rec read_until ~deadline fd buf off len =
  let rem = deadline -. Unix.gettimeofday () in
  if rem <= 0.0 then Error `Timeout
  else
    match Unix.select [ fd ] [] [] (min rem 0.5) with
    | [], _, _ -> read_until ~deadline fd buf off len
    | _ :: _, _, _ -> (
        match Unix.read fd buf off len with
        | n -> Ok n
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_until ~deadline fd buf off len)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_until ~deadline fd buf off len

let read_exact ~deadline fd dst start_off total_len =
  let pos = ref start_off in
  let rec loop () =
    if !pos >= total_len then Ok ()
    else
      match read_until ~deadline fd dst !pos (total_len - !pos) with
      | Error `Timeout -> Error (408, "Request Timeout", "HTTP request body timed out")
      | Ok 0 -> Error (400, "Bad Request", "truncated HTTP request body")
      | Ok n -> pos := !pos + n; loop ()
  in
  loop ()

let split_lines_crlf s =
  let len = String.length s in
  let rec loop start acc =
    if start > len then List.rev acc
    else
      let rec find_cr i =
        if i >= len then len
        else if s.[i] = '\r' && i + 1 < len && s.[i + 1] = '\n' then i
        else find_cr (i + 1)
      in
      let cr = find_cr start in
      let line = String.sub s start (cr - start) in
      if cr >= len then List.rev (line :: acc)
      else loop (cr + 2) (line :: acc)
  in
  loop 0 []

let parse_headers lines =
  List.filter_map
    (fun line ->
      match String.index_opt line ':' with
      | None -> None
      | Some idx ->
          let k = String.sub line 0 idx |> String.trim |> String.lowercase_ascii in
          let v =
            String.sub line (idx + 1) (String.length line - idx - 1) |> String.trim
          in
          Some (k, v))
    lines

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let is_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let parse_content_length headers =
  let has_te = List.exists (fun (k, _) -> k = "transfer-encoding") headers in
  let cl_vals =
    headers
    |> List.filter_map (fun (k, v) -> if k = "content-length" then Some v else None)
    |> List.concat_map (fun v -> String.split_on_char ',' v |> List.map String.trim)
  in
  if has_te && cl_vals <> [] then
    Error (400, "Bad Request", "conflicting Transfer-Encoding and Content-Length headers")
  else
    match cl_vals with
    | [] -> Ok 0
    | first :: rest -> (
        if not (is_digits first && List.for_all is_digits rest) then
          Error (400, "Bad Request", "invalid Content-Length header")
        else
          match int_of_string_opt first with
          | None -> Error (400, "Bad Request", "invalid Content-Length header")
          | Some n ->
              let all_equal =
                List.for_all (fun v -> match int_of_string_opt v with Some m -> m = n | None -> false) rest
              in
              if not all_equal then
                Error (400, "Bad Request", "conflicting Content-Length headers")
              else if n > max_body_bytes then
                Error (413, "Payload Too Large", Printf.sprintf "Content-Length %d exceeds 16 MiB limit" n)
              else Ok n)

type read_result =
  | Empty_eof
  | Req of request
  | Protocol_error of int * string * string

let read_http_request fd =
  let hdr_deadline = Unix.gettimeofday () +. 4.0 in
  let hdr_buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec read_headers () =
    let s = Buffer.contents hdr_buf in
    match find_header_end s with
    | Some sep when sep > max_header_bytes ->
        Error (431, "Request Header Fields Too Large", "HTTP headers too large")
    | Some sep -> Ok (s, sep)
    | None ->
        if Buffer.length hdr_buf > max_header_bytes then
          Error (431, "Request Header Fields Too Large", "HTTP headers too large")
        else
          match read_until ~deadline:hdr_deadline fd chunk 0 (Bytes.length chunk) with
          | Error `Timeout ->
              Error (408, "Request Timeout", "HTTP request headers timed out")
          | Ok 0 ->
              if Buffer.length hdr_buf = 0 then Error (0, "", "")
              else Error (400, "Bad Request", "incomplete HTTP request headers")
          | Ok n ->
              Buffer.add_subbytes hdr_buf chunk 0 n;
              read_headers ()
  in
  match read_headers () with
  | Error (0, _, _) -> Empty_eof
  | Error (code, reason, msg) -> Protocol_error (code, reason, msg)
  | Ok (raw, sep) -> (
      let header_part = String.sub raw 0 sep in
      let body_prefix_off = sep + 4 in
      let body_prefix_len = String.length raw - body_prefix_off in
      let lines = split_lines_crlf header_part in
      match lines with
      | [] -> Protocol_error (400, "Bad Request", "empty HTTP request")
      | req_line :: hdr_lines -> (
          match String.split_on_char ' ' req_line with
          | [ meth; target; _version ] when meth <> "" && target <> "" -> (
              let headers = parse_headers hdr_lines in
              match parse_content_length headers with
              | Error (code, reason, msg) -> Protocol_error (code, reason, msg)
              | Ok content_length -> (
                  let expects_continue =
                    match List.assoc_opt "expect" headers with
                    | Some v -> contains_ci v "100-continue"
                    | None -> false
                  in
                  if expects_continue && content_length > body_prefix_len then
                    write_all fd "HTTP/1.1 100 Continue\r\n\r\n";
                  let body_result =
                    if content_length = 0 then Ok ""
                    else if body_prefix_len >= content_length then
                      Ok (String.sub raw body_prefix_off content_length)
                    else
                      let body_bytes = Bytes.create content_length in
                      Bytes.blit_string raw body_prefix_off body_bytes 0
                        body_prefix_len;
                      match read_exact ~deadline:(Unix.gettimeofday () +. 25.0) fd body_bytes body_prefix_len content_length with
                      | Ok () -> Ok (Bytes.unsafe_to_string body_bytes)
                      | Error msg -> Error msg
                  in
                  match body_result with
                  | Error (code, reason, msg) -> Protocol_error (code, reason, msg)
                  | Ok body ->
                      let raw_path, raw_query =
                        match String.index_opt target '?' with
                        | None -> (target, "")
                        | Some q ->
                            ( String.sub target 0 q,
                              String.sub target (q + 1)
                                (String.length target - q - 1) )
                      in
                      let path = url_decode ~plus_as_space:false raw_path in
                      let query = parse_query raw_query in
                      Req { meth; path; query; headers; body }))
          | _ -> Protocol_error (400, "Bad Request", "malformed HTTP request line")))

let drain_unread ?(max_bytes = 262_144) ?(timeout_s = 0.2) fd =
  (try Unix.shutdown fd Unix.SHUTDOWN_SEND with Unix.Unix_error _ -> ());
  let deadline = Unix.gettimeofday () +. timeout_s in
  let sink = Bytes.create 8192 and total = ref 0 in
  let rec loop () =
    let rem = deadline -. Unix.gettimeofday () in
    if !total >= max_bytes || rem <= 0.0 then ()
    else
      match Unix.select [ fd ] [] [] (min rem 0.05) with
      | [], _, _ -> ()
      | _ :: _, _, _ -> (
          let chunk = min (Bytes.length sink) (max_bytes - !total) in
          match Unix.read fd sink 0 chunk with
          | 0 -> ()
          | n -> total := !total + n; loop ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
          | exception Unix.Unix_error _ -> ())
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      | exception Unix.Unix_error _ -> ()
  in
  loop ()

let drain_and_close ?(max_bytes = 262_144) ?(timeout_s = 0.2) fd =
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
    (fun () -> drain_unread ~max_bytes ~timeout_s fd)

let close_quietly fd =
  (try Unix.shutdown fd Unix.SHUTDOWN_SEND with Unix.Unix_error _ -> ());
  try Unix.close fd with Unix.Unix_error _ -> ()

let handle_client dispatch client_fd =
  Fun.protect
    ~finally:(fun () -> close_quietly client_fd)
    (fun () ->
      (try Unix.setsockopt_float client_fd Unix.SO_RCVTIMEO 30.0
       with Unix.Unix_error _ -> ());
      (try Unix.setsockopt_float client_fd Unix.SO_SNDTIMEO 30.0
       with Unix.Unix_error _ -> ());
      try
        match read_http_request client_fd with
        | Empty_eof -> ()
        | Protocol_error (status, reason, msg) ->
            send_response client_fd
              (json_response ~status ~reason (JObject [ ("error", JString msg) ]));
            let timeout_s = if status = 408 then 0.05 else 0.2 in
            drain_unread ~max_bytes:262_144 ~timeout_s client_fd
        | Req req ->
            let resp =
              try dispatch req
              with exn ->
                json_response ~status:500 ~reason:"Internal Server Error"
                  (JObject
                     [ ("error", JString (Printexc.to_string exn)) ])
            in
            send_response client_fd resp
      with
      | Unix.Unix_error _ -> ()
      | exn ->
          (try
             send_response client_fd
               (json_response ~status:500 ~reason:"Internal Server Error"
                  (JObject [ ("error", JString (Printexc.to_string exn)) ]))
           with Unix.Unix_error _ -> ()))
