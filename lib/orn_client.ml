(* Lazy loader and pure-OCaml HTTP client for local Apple Silicon ORN daemon. *)

open Http_json

type endpoint = { url : string; model : string; dims : int; has_cavity : bool; cold_started : bool; boot_ms : float }
type cavity_result = { state : string; p_sufficient : float; p_cavity_expand : float; p_absent : float; elapsed_ms : float }
type span_result = { has_answer : bool; answerable_prob : float; span : string; span_conf : float; elapsed_ms : float }

let ( let* ) = Result.bind

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jbool k j = match jfield k j with Some (JBool b) -> Some b | _ -> None

let jfloat k j =
  match jfield k j with
  | Some (JFloat f) -> Some f
  | Some (JInt n) -> Some (Int64.to_float n)
  | _ -> None

let jint k j =
  match jfield k j with Some (JInt n) -> Some (Int64.to_int n) | _ -> None

let default_endpoint_file () =
  let home = Option.value (Sys.getenv_opt "HOME") ~default:"/tmp" in
  Filename.concat (Filename.concat (Filename.concat home ".cache") "ufs") "orn-engine.url"

let default_model_dir () =
  let home = Option.value (Sys.getenv_opt "HOME") ~default:"/tmp" in
  Filename.concat (Filename.concat (Filename.concat (Filename.concat home ".cache") "ufs") "models") "orn-v2-108m-ufs-v2"

let default_bundle_url =
  "https://github.com/Percolation-Labs/ufs/releases/download/ufs-model-v2/orn-v2-108m-ufs-v2-darwin-arm64.tar.gz"

let rec mkdir_p dir =
  if dir <> "" && dir <> "/" && not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let pull_model ?url () =
  let src = match url with
    | Some u when String.trim u <> "" -> String.trim u
    | _ -> (match Sys.getenv_opt "UFS_MODEL_URL" with Some u when String.trim u <> "" -> String.trim u | _ -> default_bundle_url)
  in
  let dst = default_model_dir () in
  let models_root = Filename.dirname dst in
  mkdir_p models_root;
  let tmp_tgz = Filename.concat models_root (Printf.sprintf "orn-bundle-%d.tar.gz" (Unix.getpid ())) in
  Printf.eprintf "[ufs] Downloading Apple Silicon ORN-108M semantic bundle -> %s\n%!" dst;
  let cmd = Printf.sprintf "curl -fL --progress-bar %s -o %s && tar -C %s -xzf %s"
    (Filename.quote src) (Filename.quote tmp_tgz) (Filename.quote models_root) (Filename.quote tmp_tgz) in
  let rc = Sys.command cmd in
  (try Unix.unlink tmp_tgz with _ -> ());
  let bin = Filename.concat dst "orn_ufs_daemon" in
  if rc = 0 && Sys.file_exists bin then (
    (try Unix.chmod bin 0o755 with _ -> ());
    Ok bin)
  else Error ("failed to download/extract ORN model bundle from " ^ src)

let read_trimmed_file path =
  if not (Sys.file_exists path) then None
  else
    try
      let s = String.trim (In_channel.with_open_bin path In_channel.input_all) in
      if s = "" then None else Some s
    with _ -> None

let parse_http_url raw =
  let s = String.trim raw in
  if not (String.starts_with ~prefix:"http://" s) then None
  else
    let rest = String.sub s 7 (String.length s - 7) in
    let hp, path =
      match String.index_opt rest '/' with
      | None -> (rest, "/")
      | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    in
    match String.rindex_opt hp ':' with
    | None -> if hp = "" then None else Some (hp, 80, path)
    | Some c -> (
        let host = String.sub hp 0 c in
        let ps = String.sub hp (c + 1) (String.length hp - c - 1) in
        match int_of_string_opt ps with
        | Some port when host <> "" && port > 0 && port <= 65535 -> Some (host, port, path)
        | _ -> None)

let http_get_json ~url ~timeout_s =
  match parse_http_url url with
  | None -> Error ("invalid URL: " ^ url)
  | Some (host, port, path) -> (
      try
        match Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
        | [] -> Error ("cannot resolve " ^ host)
        | ai :: _ ->
            let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
            Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
              Unix.setsockopt fd Unix.TCP_NODELAY true;
              Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout_s;
              Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout_s;
              Unix.connect fd ai.ai_addr;
              let req = Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s:%d\r\nConnection: close\r\n\r\n" path host port in
              let rec send off =
                if off < String.length req then
                  send (off + Unix.write_substring fd req off (String.length req - off))
              in
              send 0;
              let buf = Buffer.create 256 and tmp = Bytes.create 1024 in
              let rec read_all () =
                match Unix.read fd tmp 0 (Bytes.length tmp) with
                | 0 -> Buffer.contents buf
                | k -> Buffer.add_subbytes buf tmp 0 k; read_all ()
                | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_all ()
              in
              let raw = read_all () in
              let n = String.length raw in
              let rec find_sep i =
                if i + 3 >= n then None
                else if raw.[i] = '\r' && raw.[i + 1] = '\n' && raw.[i + 2] = '\r' && raw.[i + 3] = '\n' then Some i
                else find_sep (i + 1)
              in
              match find_sep 0 with
              | None -> Error "malformed HTTP response"
              | Some pos ->
                  let head = String.sub raw 0 pos in
                  let sline = match String.index_opt head '\r' with Some i -> String.sub head 0 i | None -> head in
                  let code = match String.split_on_char ' ' sline with _ :: c :: _ -> Option.value (int_of_string_opt c) ~default:0 | _ -> 0 in
                  if code < 200 || code >= 300 then Error (Printf.sprintf "HTTP %d from %s" code url)
                  else Json_parser.parse (String.sub raw (pos + 4) (n - pos - 4)))
      with exn -> Error (Printexc.to_string exn))

let probe_health ~cold_started ~boot_ms base_url =
  let u = if String.ends_with ~suffix:"/" base_url then String.sub base_url 0 (String.length base_url - 1) else base_url in
  match http_get_json ~url:(u ^ "/health") ~timeout_s:0.4 with
  | Ok j when jstr "status" j = Some "ok" ->
      let model = Option.value (jstr "model" j) ~default:"orn-v2-108m-ufs" in
      let dims = Option.value (jint "dims" j) ~default:576 in
      let has_cavity = Option.value (jbool "has_cavity" j) ~default:false in
      Some { url = u; model; dims; has_cavity; cold_started; boot_ms }
  | _ -> None

let candidate_urls ?url () =
  match url with
  | Some u when String.trim u <> "" -> [ String.trim u ]
  | _ ->
      let from_env = match Sys.getenv_opt "UFS_ORN_URL" with Some u when String.trim u <> "" -> [ String.trim u ] | _ -> [] in
      let from_file = match read_trimmed_file (default_endpoint_file ()) with Some u -> [ u ] | None -> [] in
      from_env @ from_file

let is_warm ?url () =
  let rec loop = function
    | [] -> None
    | u :: rest -> (
        match probe_health ~cold_started:false ~boot_ms:0.0 u with
        | Some ep -> Some ep
        | None -> loop rest)
  in
  loop (candidate_urls ?url ())

let find_daemon_bin ?bin () =
  let path_dirs = match Sys.getenv_opt "PATH" with None -> [] | Some p -> String.split_on_char ':' p |> List.map (fun d -> Filename.concat d "orn_ufs_daemon") in
  let exe_dir = Filename.dirname Sys.executable_name in
  let env_dir = match Sys.getenv_opt "UFS_MODEL_DIR" with Some d when String.trim d <> "" -> [ Filename.concat (String.trim d) "orn_ufs_daemon" ] | _ -> [] in
  let cands =
    (match bin with Some b when String.trim b <> "" -> [ String.trim b ] | _ -> [])
    @ (match Sys.getenv_opt "UFS_ORN_BIN" with Some b when String.trim b <> "" -> [ String.trim b ] | _ -> [])
    @ env_dir
    @ [ Filename.concat (default_model_dir ()) "orn_ufs_daemon"; Filename.concat exe_dir "orn_ufs_daemon"; "/opt/homebrew/bin/orn_ufs_daemon" ]
    @ path_dirs
  in
  List.find_opt (fun p -> Sys.file_exists p && not (Sys.is_directory p)) cands

let spawn_daemon ~bin ~ep_file ~idle_sec =
  mkdir_p (Filename.dirname ep_file);
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
  Fun.protect ~finally:(fun () -> try Unix.close devnull with _ -> ()) (fun () ->
    let args = [| bin; "--port"; "0"; "--idle-sec"; string_of_int idle_sec; "--endpoint-file"; ep_file |] in
    ignore (Unix.create_process bin args devnull devnull devnull))

let ensure_ready ?url ?bin ?(idle_sec = 600) () =
  match is_warm ?url () with
  | Some ep -> Ok ep
  | None -> (
      match url with
      | Some u when String.trim u <> "" -> Error ("ORN endpoint unreachable: " ^ String.trim u)
      | _ ->
      let daemon_res =
        match find_daemon_bin ?bin () with
        | Some b -> Ok b
        | None when Sys.getenv_opt "UFS_NO_AUTO_DOWNLOAD" = Some "1" ->
            Error "orn_ufs_daemon not found (run `ufs model pull` or set UFS_ORN_BIN)"
        | None -> pull_model ()
      in
      let* daemon_bin = daemon_res in
      let t0 = Unix.gettimeofday () in
      let ep_file = default_endpoint_file () in
      (try Unix.unlink ep_file with Unix.Unix_error _ -> ());
      spawn_daemon ~bin:daemon_bin ~ep_file ~idle_sec;
      let deadline = t0 +. 10.0 in
      let rec wait () =
        if Unix.gettimeofday () > deadline then Error "timed out waiting for orn_ufs_daemon to become ready"
        else match read_trimmed_file ep_file with
        | Some u -> (match probe_health ~cold_started:true ~boot_ms:((Unix.gettimeofday () -. t0) *. 1000.0) u with Some ep -> Ok ep | None -> Thread.delay 0.05; wait ())
        | None -> Thread.delay 0.05; wait ()
      in wait ())

let embed_batch ep texts =
  if texts = [] then Ok ([], 0.0)
  else
    let body = json_to_string (JObject [ ("texts", JArray (List.map (fun s -> JString s) texts)) ]) in
    let* raw = Semantic_http.post_json ~url:(ep.url ^ "/v1/embed") ~timeout_s:60.0 ~auth_header:None body in
    let* j = Json_parser.parse raw in
    let ms = Option.value (jfloat "elapsed_ms" j) ~default:0.0 in
    match jfield "vectors" j with
    | Some (JArray vs) ->
        let rec parse_all acc = function
          | [] ->
              let out = List.rev acc in
              if List.length out <> List.length texts then
                Error (Printf.sprintf "ORN /v1/embed returned %d vectors for %d texts" (List.length out) (List.length texts))
              else Ok (out, ms)
          | JArray nums :: rest ->
              let arr =
                Array.of_list
                  (List.map (function JFloat f -> f | JInt n -> Int64.to_float n | _ -> 0.0) nums)
              in
              parse_all (arr :: acc) rest
          | _ -> Error "malformed vector array in /v1/embed response"
        in
        parse_all [] vs
    | _ -> Error "missing 'vectors' in /v1/embed response"

let judge_candidates ep ~question ?known_fact candidates =
  if candidates = [] then Ok ([], 0.0)
  else
    let fields =
      [ ("question", JString question); ("candidates", JArray (List.map (fun s -> JString s) candidates)) ]
      @ match known_fact with Some f when String.trim f <> "" -> [ ("known_fact", JString f) ] | _ -> []
    in
    let body = json_to_string (JObject fields) in
    let* raw = Semantic_http.post_json ~url:(ep.url ^ "/v1/judge") ~timeout_s:30.0 ~auth_header:None body in
    let* j = Json_parser.parse raw in
    let ms = Option.value (jfloat "elapsed_ms" j) ~default:0.0 in
    match jfield "results" j with
    | Some (JArray xs) ->
        let scores =
          List.map
            (fun item ->
              let p = Option.value (jfloat "noul" item) ~default:(Option.value (jfloat "probability" item) ~default:0.5) in
              let z = Option.value (jfloat "logit" item) ~default:0.0 in
              (z, p))
            xs
        in
        if List.length scores <> List.length candidates then
          Error (Printf.sprintf "ORN /v1/judge returned %d scores for %d candidates" (List.length scores) (List.length candidates))
        else Ok (scores, ms)
    | _ -> Error "missing 'results' in /v1/judge response"

let check_cavity ep ~question ~evidence =
  let body = json_to_string (JObject [ ("question", JString question); ("evidence", JString evidence) ]) in
  let* raw = Semantic_http.post_json ~url:(ep.url ^ "/v1/cavity") ~timeout_s:15.0 ~auth_header:None body in
  let* j = Json_parser.parse raw in
  Ok {
    state = Option.value (jstr "state" j) ~default:"CAVITY_EXPAND";
    p_sufficient = Option.value (jfloat "p_sufficient" j) ~default:0.0;
    p_cavity_expand = Option.value (jfloat "p_cavity_expand" j) ~default:0.5;
    p_absent = Option.value (jfloat "p_absent" j) ~default:0.0;
    elapsed_ms = Option.value (jfloat "elapsed_ms" j) ~default:0.0;
  }

let extract_span ep ~question ~passage =
  let body = json_to_string (JObject [ ("question", JString question); ("passage", JString passage) ]) in
  let* raw = Semantic_http.post_json ~url:(ep.url ^ "/v1/extract") ~timeout_s:30.0 ~auth_header:None body in
  let* j = Json_parser.parse raw in
  Ok
    {
      has_answer = Option.value (jbool "has_answer" j) ~default:false;
      answerable_prob = Option.value (jfloat "answerable_prob" j) ~default:0.0;
      span = Option.value (jstr "span" j) ~default:"";
      span_conf = Option.value (jfloat "span_conf" j) ~default:0.0;
      elapsed_ms = Option.value (jfloat "elapsed_ms" j) ~default:0.0;
    }
