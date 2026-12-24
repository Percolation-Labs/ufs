(* Stateless typed decision-model judge for bounded semantic joins & expansion.
   Supports Jev / HTTP classifier endpoints over pure OCaml Unix sockets, a
   built-in deterministic lexical judge, and custom OCaml callbacks. *)

open Http_json

type verdict = {
  matched : bool;
  label : string;
  probability : float;
  model : string;
}

type config =
  | Lexical of { min_probability : float }
  | Http of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      auth_header : string option;
    }
  | Custom of (criterion:string -> rows:Reconstruct.rel_row list -> (verdict, string) result)

let tokenize s =
  let tbl = Hashtbl.create 32 in
  let buf = Buffer.create 24 in
  let flush () =
    if Buffer.length buf >= 2 then (
      let tok = Buffer.contents buf in
      Hashtbl.replace tbl tok ();
      Buffer.clear buf)
    else Buffer.clear buf
  in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char buf c
      else flush ())
    s;
  flush ();
  tbl

let collect_json_values buf j =
  let rec walk = function
    | JString s -> Buffer.add_char buf ' '; Buffer.add_string buf s
    | JInt n -> Buffer.add_char buf ' '; Buffer.add_string buf (Int64.to_string n)
    | JFloat f -> Buffer.add_char buf ' '; Buffer.add_string buf (Printf.sprintf "%g" f)
    | JBool b -> Buffer.add_char buf ' '; Buffer.add_string buf (if b then "true" else "false")
    | JNull -> ()
    | JArray xs -> List.iter walk xs
    | JObject fs -> List.iter (fun (_, v) -> walk v) fs
  in
  walk j

let row_text (r : Reconstruct.rel_row) =
  let buf = Buffer.create 128 in
  Buffer.add_string buf r.key;
  (match Json_parser.parse r.payload with
  | Ok j -> collect_json_values buf j
  | Error _ -> Buffer.add_char buf ' '; Buffer.add_string buf r.payload);
  Buffer.contents buf

let jaccard a b =
  let sa = Hashtbl.length a and sb = Hashtbl.length b in
  if sa = 0 || sb = 0 then 0.0
  else
    let hits =
      Hashtbl.fold (fun k () acc -> if Hashtbl.mem b k then acc + 1 else acc) a 0
    in
    let union = sa + sb - hits in
    if union <= 0 then 0.0 else float_of_int hits /. float_of_int union

let lexical_similarity ~criterion (left : Reconstruct.rel_row) (right : Reconstruct.rel_row) =
  let ta = tokenize (row_text left) and tb = tokenize (row_text right) in
  let base = jaccard ta tb in
  if base <= 0.0 then 0.0
  else
    let tc = tokenize criterion in
    let boost =
      if Hashtbl.length tc = 0 then 0.0
      else
        let both_c =
          Hashtbl.fold
            (fun k () acc -> if Hashtbl.mem ta k && Hashtbl.mem tb k then acc + 1 else acc)
            tc 0
        in
        0.15 *. (float_of_int both_c /. float_of_int (Hashtbl.length tc))
    in
    min 1.0 (base +. boost)

let judge_lexical ~min_probability ~criterion ~rows =
  match rows with
  | [] -> Ok { matched = false; label = "no_match"; probability = 0.0; model = "lexical-v1" }
  | [ single ] ->
      let s = jaccard (tokenize criterion) (tokenize (row_text single)) in
      let matched = s >= min_probability in
      Ok { matched; label = (if matched then "match" else "no_match"); probability = s; model = "lexical-v1" }
  | first :: rest ->
      let rec pair_min prev acc = function
        | [] -> acc
        | next :: tl ->
            let s = lexical_similarity ~criterion prev next in
            pair_min next (min acc s) tl
      in
      let prob = pair_min first 1.0 rest in
      let matched = prob >= min_probability in
      Ok { matched; label = (if matched then "match" else "no_match"); probability = prob; model = "lexical-v1" }

type parsed_url = { host : string; port : int; path : string }

let parse_http_url raw =
  let s = String.trim raw in
  if not (String.starts_with ~prefix:"http://" s) then
    Error "HTTP decision evaluator currently supports http://host:port/path URLs"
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

let read_all fd =
  let buf = Buffer.create 1024 in
  let tmp = Bytes.create 2048 in
  let rec loop () =
    match Unix.read fd tmp 0 (Bytes.length tmp) with
    | 0 -> Buffer.contents buf
    | n ->
        Buffer.add_subbytes buf tmp 0 n;
        loop ()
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

let http_post_json ~url ~timeout_s ~auth_header body =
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
                let auth_line =
                  match auth_header with None -> "" | Some h -> "Authorization: " ^ h ^ "\r\n"
                in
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
                let raw = read_all fd in
                match split_http_body raw with
                | None -> Error "malformed HTTP response from decision evaluator"
                | Some (head, resp_body) ->
                    let status_line =
                      match String.index_opt head '\r' with Some i -> String.sub head 0 i | None -> head
                    in
                    let parts = String.split_on_char ' ' status_line in
                    let code = match parts with _ :: c :: _ -> Option.value (int_of_string_opt c) ~default:0 | _ -> 0 in
                    if code >= 200 && code < 300 then Ok resp_body
                    else Error (Printf.sprintf "decision evaluator returned HTTP %d: %s" code resp_body))
      with
      | Unix.Unix_error (err, fn, _) ->
          Error (Printf.sprintf "decision evaluator %s failed: %s" fn (Unix.error_message err))
      | exn -> Error ("decision evaluator error: " ^ Printexc.to_string exn))

let row_to_json (r : Reconstruct.rel_row) =
  let payload_j = match Json_parser.parse r.payload with Ok j -> j | Error _ -> JString r.payload in
  JObject
    [
      ("entity_type", JString r.entity_type);
      ("key", JString r.key);
      ("rev", JInt r.rev);
      ("lsn", JInt r.lsn);
      ("schema", JString r.schema);
      ("author", JString r.author);
      ("payload", payload_j);
    ]

let parse_http_verdict ~default_model ~min_probability body =
  match Json_parser.parse body with
  | Error e -> Error ("invalid evaluator JSON: " ^ e)
  | Ok (JObject fs) ->
      let selected =
        match List.assoc_opt "selected" fs with
        | Some (JString s) -> String.trim s
        | _ -> ""
      in
      let model =
        match List.assoc_opt "model" fs with
        | Some (JString s) when String.trim s <> "" -> String.trim s
        | _ -> default_model
      in
      let prob_opt =
        match List.assoc_opt "probabilities" fs with
        | Some (JObject ps) -> (
            let lookup k =
              match List.assoc_opt k ps with
              | Some (JFloat f) -> Some f
              | Some (JInt n) -> Some (Int64.to_float n)
              | _ -> None
            in
            match lookup "match" with
            | Some f -> Some f
            | None -> if selected <> "" then lookup selected else None)
        | _ -> (
            match List.assoc_opt "probability" fs with
            | Some (JFloat f) -> Some f
            | Some (JInt n) -> Some (Int64.to_float n)
            | _ -> None)
      in
      let prob = Option.value prob_opt ~default:(if selected = "match" then 1.0 else 0.0) in
      let prob = min 1.0 (max 0.0 prob) in
      let label = if selected <> "" then selected else if prob >= min_probability then "match" else "no_match" in
      let matched = (label = "match" || label = "true" || label = "yes") && prob >= min_probability in
      Ok { matched; label; probability = prob; model }
  | Ok _ -> Error "evaluator response must be a JSON object"

let judge cfg ~criterion ~known_at ~valid_at ~rows =
  match cfg with
  | Lexical { min_probability } -> judge_lexical ~min_probability ~criterion ~rows
  | Custom fn -> fn ~criterion ~rows
  | Http { url; model; min_probability; timeout_s; auth_header } ->
      let req_json =
        JObject
          [
            ("model", JString model);
            ("criterion", JString criterion);
            ("known_at", JInt known_at);
            ("valid_at", JInt valid_at);
            ("options", JArray [ JString "match"; JString "no_match" ]);
            ("rows", JArray (List.map row_to_json rows));
          ]
      in
      (match http_post_json ~url ~timeout_s ~auth_header (json_to_string req_json) with
      | Error e -> Error e
      | Ok body -> parse_http_verdict ~default_model:model ~min_probability body)
