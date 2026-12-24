(* Minimal pure-OCaml HTTP (Unix sockets) and HTTPS (curl via process args)
   JSON POST client for typed decision model evaluators. *)

type parsed_url = { host : string; port : int; path : string }

let parse_http_url raw =
  let s = String.trim raw in
  if not (String.starts_with ~prefix:"http://" s) then
    Error "expected http:// URL"
  else
    let rest = String.sub s 7 (String.length s - 7) in
    let hostport, path =
      match String.index_opt rest '/' with
      | None -> (rest, "/")
      | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    in
    match String.rindex_opt hostport ':' with
    | None -> if hostport = "" then Error "empty evaluator host" else Ok { host = hostport; port = 80; path }
    | Some col -> (
        let host = String.sub hostport 0 col in
        let port_s = String.sub hostport (col + 1) (String.length hostport - col - 1) in
        match int_of_string_opt port_s with
        | Some port when host <> "" && port > 0 && port <= 65535 -> Ok { host; port; path }
        | _ -> Error ("invalid evaluator URL: " ^ raw))

let read_all_fd fd =
  let buf = Buffer.create 1024 and tmp = Bytes.create 4096 in
  let rec loop () =
    match Unix.read fd tmp 0 (Bytes.length tmp) with
    | 0 -> Buffer.contents buf
    | n -> Buffer.add_subbytes buf tmp 0 n; loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()

let split_http_body raw =
  let n = String.length raw in
  let rec find i =
    if i + 3 >= n then None
    else if raw.[i] = '\r' && raw.[i + 1] = '\n' && raw.[i + 2] = '\r' && raw.[i + 3] = '\n' then
      Some (String.sub raw 0 i, String.sub raw (i + 4) (n - i - 4))
    else find (i + 1)
  in
  find 0

let post_plaintext ~url ~timeout_s ~auth_header body =
  match parse_http_url url with
  | Error e -> Error e
  | Ok ep -> (
      try
        match Unix.getaddrinfo ep.host (string_of_int ep.port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
        | [] -> Error ("cannot resolve evaluator host: " ^ ep.host)
        | ai :: _ ->
            let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
              (fun () ->
                Unix.setsockopt fd Unix.TCP_NODELAY true;
                Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout_s;
                Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout_s;
                Unix.connect fd ai.ai_addr;
                let auth_line = match auth_header with None -> "" | Some h -> "Authorization: " ^ h ^ "\r\n" in
                let req =
                  Printf.sprintf
                    "POST %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                    ep.path ep.host ep.port auth_line (String.length body) body
                in
                let rec send off =
                  if off < String.length req then
                    let k = Unix.write_substring fd req off (String.length req - off) in
                    send (off + k)
                in
                send 0;
                match split_http_body (read_all_fd fd) with
                | None -> Error "malformed HTTP response from decision evaluator"
                | Some (head, resp_body) ->
                    let status_line = match String.index_opt head '\r' with Some i -> String.sub head 0 i | None -> head in
                    let code =
                      match String.split_on_char ' ' status_line with
                      | _ :: c :: _ -> Option.value (int_of_string_opt c) ~default:0
                      | _ -> 0
                    in
                    if code >= 200 && code < 300 then Ok resp_body
                    else Error (Printf.sprintf "decision evaluator returned HTTP %d: %s" code resp_body))
      with
      | Unix.Unix_error (err, fn, _) -> Error (Printf.sprintf "decision evaluator %s failed: %s" fn (Unix.error_message err))
      | exn -> Error ("decision evaluator error: " ^ Printexc.to_string exn))

let read_all_chan ic =
  let buf = Buffer.create 1024 and tmp = Bytes.create 4096 in
  let rec loop () =
    let n = input ic tmp 0 (Bytes.length tmp) in
    if n = 0 then Buffer.contents buf else (Buffer.add_subbytes buf tmp 0 n; loop ())
  in
  loop ()

let post_https ~url ~timeout_s ~auth_header body =
  let cfg_file =
    match auth_header with
    | None -> None
    | Some h ->
        let path = Filename.temp_file "ufs-jev-" ".cfg" in
        Unix.chmod path 0o600;
        let oc = open_out path in
        Fun.protect ~finally:(fun () -> close_out oc) (fun () ->
            let escaped = String.concat "\\\"" (String.split_on_char '"' h) in
            Printf.fprintf oc "header = \"Authorization: %s\"\n" escaped);
        Some path
  in
  Fun.protect
    ~finally:(fun () -> Option.iter (fun p -> try Unix.unlink p with Sys_error _ -> ()) cfg_file)
    (fun () ->
      try
        let timeout_str = Printf.sprintf "%.2f" (max 0.5 timeout_s) in
        let cfg_args = match cfg_file with None -> [] | Some p -> [ "-K"; p ] in
        let argv =
          Array.of_list
            ([ "curl"; "-sS"; "--max-time"; timeout_str; "-X"; "POST";
               "-H"; "Content-Type: application/json" ]
             @ cfg_args
             @ [ "--data-binary"; "@-"; "-w"; "\n%{http_code}"; url ])
        in
        let ic, oc, ec = Unix.open_process_args_full "curl" argv (Unix.environment ()) in
        output_string oc body;
        close_out oc;
        let out = read_all_chan ic and err = read_all_chan ec in
        match Unix.close_process_full (ic, oc, ec) with
        | Unix.WEXITED 0 -> (
            match String.rindex_opt out '\n' with
            | None -> Error "malformed HTTPS response from decision evaluator"
            | Some nl ->
                let resp_body = String.sub out 0 nl in
                let code_s = String.trim (String.sub out (nl + 1) (String.length out - nl - 1)) in
                let code = Option.value (int_of_string_opt code_s) ~default:0 in
                if code >= 200 && code < 300 then Ok resp_body
                else Error (Printf.sprintf "decision evaluator returned HTTP %d: %s" code resp_body))
        | _ -> Error ("HTTPS decision evaluator call failed: " ^ String.trim err)
      with exn -> Error ("HTTPS decision evaluator error: " ^ Printexc.to_string exn))

let post_json ~url ~timeout_s ~auth_header body =
  let u = String.trim url in
  if String.starts_with ~prefix:"https://" u then post_https ~url:u ~timeout_s ~auth_header body
  else if String.starts_with ~prefix:"http://" u then post_plaintext ~url:u ~timeout_s ~auth_header body
  else Error ("evaluator URL must start with http:// or https://: " ^ u)
