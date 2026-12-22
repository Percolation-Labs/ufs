(* Minimal HTTP/1.1 client with Content-Length reads, node round-robin retry,
   Bearer auth, and latency percentiles for the Recollect graph benchmark. *)

open Recollect
open Http_json

type endpoint = { host : string; port : int; raw : string }

let parse_endpoint raw =
  let s =
    if String.starts_with ~prefix:"http://" raw then String.sub raw 7 (String.length raw - 7)
    else raw
  in
  let s = match String.index_opt s '/' with Some i -> String.sub s 0 i | None -> s in
  match String.rindex_opt s ':' with
  | Some i ->
      {
        host = String.sub s 0 i;
        port = int_of_string (String.sub s (i + 1) (String.length s - i - 1));
        raw;
      }
  | None -> { host = s; port = 7420; raw }

let env_token () =
  let get k = match Sys.getenv_opt k with Some v when String.trim v <> "" -> Some v | _ -> None in
  match get "RECOLLECT_TOKEN" with
  | Some _ as t -> t
  | None -> ( match get "UF_RECOLLECT_TOKEN" with Some _ as t -> t | None -> get "UF_TOKEN" )

let rec send_all fd s off len =
  if len > 0 then
    match Unix.write_substring fd s off len with
    | 0 -> failwith "short write"
    | n -> send_all fd s (off + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> send_all fd s off len

let find_sep buf =
  let s = Buffer.contents buf in
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r' && s.[i + 3] = '\n' then Some i
    else loop (i + 1)
  in
  loop 0

let parse_content_length hdrs =
  hdrs |> String.split_on_char '\n'
  |> List.find_map (fun line ->
         match String.index_opt line ':' with
         | None -> None
         | Some i ->
             let k = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
             if k = "content-length" then
               int_of_string_opt (String.trim (String.sub line (i + 1) (String.length line - i - 1)))
             else None)

let read_response fd =
  let buf = Buffer.create 1024 and tmp = Bytes.create 8192 in
  let sep = ref None and cl = ref None in
  let rec loop () =
    match !sep, !cl with
    | Some s, Some n when Buffer.length buf >= s + 4 + n -> ()
    | _ -> (
        match Unix.read fd tmp 0 (Bytes.length tmp) with
        | 0 -> ()
        | n ->
            Buffer.add_subbytes buf tmp 0 n;
            if !sep = None then (
              match find_sep buf with
              | Some idx ->
                  sep := Some idx;
                  cl := parse_content_length (Buffer.sub buf 0 idx)
              | None -> ());
            loop ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ())
  in
  loop ();
  let raw = Buffer.contents buf in
  match !sep with
  | None -> Error "malformed HTTP response"
  | Some idx -> (
      let hdrs = String.sub raw 0 idx in
      let body =
        match !cl with
        | Some n ->
            let avail = min n (max 0 (String.length raw - idx - 4)) in
            String.sub raw (idx + 4) avail
        | None -> String.sub raw (idx + 4) (String.length raw - idx - 4)
      in
      let first = List.hd (String.split_on_char '\r' hdrs) in
      match String.split_on_char ' ' first with
      | _ :: code :: _ -> (
          match int_of_string_opt code with
          | Some c -> Ok (c, body)
          | None -> Error ("bad status code: " ^ code))
      | _ -> Error "bad status line")

let request ?(timeout = 10.0) ?token ~(ep : endpoint) ~meth ~path ?(body = "") () =
  try
    let addrs = Unix.getaddrinfo ep.host (string_of_int ep.port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] in
    match addrs with
    | [] -> Error ("cannot resolve " ^ ep.host)
    | ai :: _ ->
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
          (fun () ->
            Unix.setsockopt fd Unix.TCP_NODELAY true;
            Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
            Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
            Unix.connect fd ai.ai_addr;
            let auth = match token with Some t -> "Authorization: Bearer " ^ t ^ "\r\n" | None -> "" in
            let req =
              Printf.sprintf
                "%s %s HTTP/1.1\r\nHost: %s:%d\r\n%sContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                meth path ep.host ep.port auth (String.length body) body
            in
            send_all fd req 0 (String.length req);
            read_response fd)
  with
  | Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s: %s" fn (Unix.error_message e))
  | Failure m -> Error m

let call_retry ?token ?(max_tries = 12) ~endpoints ~meth ~path ?(body = "") () =
  let n = Array.length endpoints in
  let start = Random.int n in
  let rec loop attempt retries_503 =
    let ep = endpoints.((start + attempt) mod n) in
    match request ?token ~ep ~meth ~path ~body () with
    | Ok (503, _) when attempt + 1 < max_tries ->
        Thread.delay (0.04 +. float_of_int (min 5 attempt) *. 0.03);
        loop (attempt + 1) (retries_503 + 1)
    | Ok (c, b) -> Ok (c, b, retries_503)
    | Error _ when attempt + 1 < max_tries ->
        Thread.delay 0.05;
        loop (attempt + 1) (retries_503 + 1)
    | Error e -> Error e
  in
  loop 0 0

let jparse s = match Json_parser.parse s with Ok j -> Ok j | Error e -> Error e
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jint k j = match jfield k j with Some (JInt n) -> Some n | _ -> None
let jlist k j = match jfield k j with Some (JArray xs) -> Some xs | _ -> None

let percentile (xs : float array) p =
  let n = Array.length xs in
  if n = 0 then 0.0
  else
    let idx = min (n - 1) (max 0 (int_of_float (Float.floor (p *. float_of_int (n - 1))))) in
    xs.(idx)
