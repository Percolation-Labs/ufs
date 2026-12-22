(* Shared minimal HTTP/1.1 client with Content-Length-aware reads (avoids EOF
   stalls on half-closed SPDY/kubectl port-forward streams). *)

let first_token_env () =
  List.find_map
    (fun k ->
      match Sys.getenv_opt k with
      | Some s when String.trim s <> "" -> Some (String.trim s)
      | _ -> None)
    [ "RECOLLECT_TOKEN"; "UF_RECOLLECT_TOKEN"; "UF_TOKEN" ]

let find_header_end s =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r' && s.[i + 3] = '\n' then Some i
    else loop (i + 1)
  in
  loop 0

let parse_content_length hdr =
  let lines = String.split_on_char '\n' hdr in
  List.find_map
    (fun raw_line ->
      let line = String.trim raw_line in
      match String.index_opt line ':' with
      | None -> None
      | Some idx ->
          let k = String.sub line 0 idx |> String.trim |> String.lowercase_ascii in
          if k = "content-length" then
            let v = String.sub line (idx + 1) (String.length line - idx - 1) |> String.trim in
            match int_of_string_opt v with Some n when n >= 0 -> Some n | _ -> None
          else None)
    lines

let read_http_response fd =
  let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
  let hdr_sep = ref None and content_len = ref None in
  let update_headers () =
    if !hdr_sep = None && Buffer.length buf >= 4 then
      let s = Buffer.contents buf in
      match find_header_end s with
      | None -> ()
      | Some sep ->
          hdr_sep := Some sep;
          content_len := parse_content_length (String.sub s 0 sep)
  in
  let is_complete () =
    match (!hdr_sep, !content_len) with
    | Some sep, Some n -> Buffer.length buf >= sep + 4 + n
    | _ -> false
  in
  let rec recv () =
    if is_complete () then ()
    else
      match Unix.read fd tmp 0 4096 with
      | 0 -> ()
      | k ->
          Buffer.add_subbytes buf tmp 0 k;
          update_headers ();
          recv ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
  in
  recv ();
  let raw = Buffer.contents buf in
  match !hdr_sep with
  | None -> Error "truncated HTTP response"
  | Some idx -> (
      let hdr = String.sub raw 0 idx in
      let avail = String.length raw - idx - 4 in
      let body_len = match !content_len with Some n -> min n avail | None -> avail in
      let body = String.sub raw (idx + 4) (max 0 body_len) in
      let line = List.hd (String.split_on_char '\r' hdr) in
      match String.split_on_char ' ' line with
      | _ :: code :: _ -> (
          match int_of_string_opt code with
          | Some c -> Ok (c, body)
          | None -> Error ("bad HTTP status: " ^ line))
      | _ -> Error ("malformed HTTP status: " ^ line))

let request ?(timeout = 3.5) ?bearer_token ~host ~port ~meth ~path ?(body = "") () =
  try
    match Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
    | [] -> Error ("cannot resolve " ^ host)
    | ai :: _ ->
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
          (fun () ->
            Unix.setsockopt fd Unix.TCP_NODELAY true;
            Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
            Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
            let rec conn () =
              try Unix.connect fd ai.ai_addr with Unix.Unix_error (Unix.EINTR, _, _) -> conn ()
            in
            conn ();
            let auth_hdr =
              match bearer_token with
              | Some t when String.trim t <> "" -> Printf.sprintf "Authorization: Bearer %s\r\n" (String.trim t)
              | _ -> ""
            in
            let req =
              Printf.sprintf
                "%s %s HTTP/1.1\r\nHost: %s:%d\r\n%sContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                meth path host port auth_hdr (String.length body) body
            in
            let rec send off =
              if off < String.length req then
                match Unix.write_substring fd req off (String.length req - off) with
                | k -> send (off + k)
                | exception Unix.Unix_error (Unix.EINTR, _, _) -> send off
            in
            send 0;
            read_http_response fd)
  with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s: %s" fn (Unix.error_message e))
