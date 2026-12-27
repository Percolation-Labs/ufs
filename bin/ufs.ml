(* UFS command-line interface: `ufs ask`, `ufs repl`, `ufs ingest`, `ufs status`.
   Lazily boots the Apple Silicon Metal 3 ORN daemon only when semantic queries run. *)

open Recollect

let fail msg = Printf.eprintf "ufs: %s\n%!" msg; exit 1

let default_dir () =
  match Sys.getenv_opt "UFS_DIR" with
  | Some d when String.trim d <> "" -> String.trim d
  | _ ->
      if Sys.file_exists ".ufs" && Sys.is_directory ".ufs" then ".ufs"
      else Filename.concat (Option.value (Sys.getenv_opt "HOME") ~default:"/tmp") ".ufs"

let parse_int flag s = match int_of_string_opt s with Some n -> n | None -> fail (Printf.sprintf "invalid %s integer: %s" flag s)
let parse_int64 flag s = match Int64.of_string_opt s with Some n -> n | None -> fail (Printf.sprintf "invalid %s integer: %s" flag s)
let parse_hops s = let h = parse_int "--hops" s in if h < 1 || h > 16 then fail "--hops must be between 1 and 16" else h

let parse_as_of raw =
  match Int64.of_string_opt raw with
  | Some ms -> ms
  | None -> (
      match String.split_on_char '-' raw with
      | [ ys; ms; ds ] -> (
          match (int_of_string_opt ys, int_of_string_opt ms, int_of_string_opt ds) with
          | Some y, Some m, Some d when y >= 1970 && m >= 1 && m <= 12 && d >= 1 && d <= 31 ->
              let tm = { Unix.tm_sec = 59; tm_min = 59; tm_hour = 23; tm_mday = d; tm_mon = m - 1;
                         tm_year = y - 1900; tm_wday = 0; tm_yday = 0; tm_isdst = false } in
              let t, norm = Unix.mktime tm in
              if norm.tm_year + 1900 <> y || norm.tm_mon + 1 <> m || norm.tm_mday <> d then fail ("invalid --as-of calendar date: " ^ raw)
              else Int64.of_float (t *. 1000.0)
          | _ -> fail ("invalid --as-of date: " ^ raw))
      | _ -> fail ("invalid --as-of value (expected YYYY-MM-DD or epoch ms): " ^ raw))

let now_ms () = Int64.of_float (Unix.gettimeofday () *. 1000.0)
let req_seq = ref 0

let append_record store ~entity_type ~key ~title ~text ?(refs = []) () =
  let payload = Http_json.json_to_string (Http_json.JObject [
    ("title", Http_json.JString (Semantic_bm25.sanitize_utf8 title));
    ("text", Http_json.JString (Semantic_bm25.sanitize_utf8 text)) ]) in
  let now = now_ms () in
  incr req_seq;
  let inp : Disk_store.append_input = {
    request_id = Printf.sprintf "ufs-cli-%Ld-%d" now !req_seq; commit_ts_ms = now;
    valid_from_ms = now; valid_to_ms = None; entity_type; key; kind = Frame.Live;
    schema = "doc@1"; author = "ufs-cli"; basis = []; refs; payload; expected_rev = None; expected_lsn = None;
  } in
  match Disk_store.append store inp with
  | Disk_store.Committed _ -> () | Disk_store.Rejected msg -> fail ("append rejected: " ^ msg)
  | Disk_store.Unresolved { reason; _ } -> fail ("append unresolved: " ^ reason)

let ingest_tsv store ~entity_type ~max_records path =
  let ic = open_in_bin path and n = ref 0 in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
    try while !n < max_records do
      match String.split_on_char '\t' (input_line ic) with
      | id :: title :: (_ :: _ as rest) ->
          let k = String.trim id and body = String.trim (String.concat " " rest) in
          if k <> "" && body <> "" then (append_record store ~entity_type ~key:k ~title:(String.trim title) ~text:body (); incr n)
      | _ -> ()
    done with End_of_file -> ());
  !n

let split_markdown_sections ~base_key raw =
  Semantic_bm25.split_markdown_chunks ~base_key ~max_c:760 ~overlap:120 raw

let rec collect_text_files acc path =
  if not (Sys.file_exists path) then acc
  else if Sys.is_directory path then
    let b = Filename.basename path in
    if b = ".git" || b = "_build" || b = "node_modules" || b = ".ufs" then acc
    else Sys.readdir path |> Array.to_list |> List.sort compare
         |> List.fold_left (fun a f -> collect_text_files a (Filename.concat path f)) acc
  else
    let ext = String.lowercase_ascii (Filename.extension path) in
    if ext = ".md" || ext = ".txt" || ext = ".rst" then path :: acc else acc

let strip_trailing_slashes p =
  let i = ref (String.length p) in
  while !i > 1 && p.[!i - 1] = '/' do decr i done;
  String.sub p 0 !i

let ingest_path store ~entity_type ~max_records path =
  if not (Sys.file_exists path) then fail ("path not found: " ^ path);
  let path = strip_trailing_slashes path in
  if Filename.check_suffix path ".tsv" then ingest_tsv store ~entity_type ~max_records path
  else
    let files = List.rev (collect_text_files [] path) and n = ref 0 in
    let root_prefix = if Sys.is_directory path then path ^ "/" else Filename.dirname path ^ "/" in
    List.iter (fun f ->
      if !n < max_records then
        let rel = if String.starts_with ~prefix:root_prefix f then String.sub f (String.length root_prefix) (String.length f - String.length root_prefix) else Filename.basename f in
        let secs = split_markdown_sections ~base_key:rel (In_channel.with_open_bin f In_channel.input_all) in
        let stream = (Disk_store.stats store).stream in
        let prev_key = ref None in
        List.iter (fun (sk, stitle, sbody) ->
          if !n < max_records then (
            let refs = match !prev_key with
              | None -> []
              | Some pk -> [ { Frame.edge_kind = "next_section"; target_stream = stream; target_type = entity_type; target_key = pk; target_rev = None } ]
            in
            append_record store ~entity_type ~key:sk ~title:stitle ~text:sbody ~refs ();
            prev_key := Some sk; incr n)) secs) files;
    !n

let with_store dir f =
  match Disk_store.open_store ~dir () with
  | Error msg -> fail ("open_store failed: " ^ msg)
  | Ok store -> Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () -> f store)

let ask_remote ~base_url ~question ~keys_only ~max_hops ~use_vectors ~known_at ~valid_at ~entity_type ~orn_url =
  let u = if String.ends_with ~suffix:"/" base_url then String.sub base_url 0 (String.length base_url - 1) else base_url in
  let fields =
    [ ("question", Http_json.JString question); ("keys_only", Http_json.JBool keys_only);
      ("hops", Http_json.JInt (Int64.of_int max_hops)); ("use_vectors", Http_json.JBool use_vectors) ]
    @ (match known_at with Some k -> [ ("known_at", Http_json.JInt k) ] | None -> [])
    @ (match valid_at with Some v -> [ ("valid_at", Http_json.JInt v) ] | None -> [])
    @ (match entity_type with Some t -> [ ("entity_type", Http_json.JString t) ] | None -> [])
    @ (match orn_url with Some o -> [ ("orn_url", Http_json.JString o) ] | None -> [])
  in
  let body = Http_json.json_to_string (Http_json.JObject fields) in
  match Semantic_http.post_json ~url:(u ^ "/v1/ask") ~timeout_s:30.0 ~auth_header:None body with
  | Error e -> Error e
  | Ok raw -> (match Http_json.Json_parser.parse raw with Error e -> Error e | Ok j -> Semantic_ask.of_json j)

let cmd_ask args =
  let dir = ref (default_dir ()) and trace = ref false and json = ref false and keys_only = ref false in
  let use_vectors = ref true and max_hops = ref 6 and valid_at = ref None and known_at = ref None in
  let entity_type = ref None and orn_url = ref None and remote_url = ref None and q_parts = ref [] in
  let rec parse = function
    | [] -> ()
    | "--dir" :: d :: rest -> dir := d; parse rest
    | "--url" :: u :: rest -> remote_url := Some u; parse rest
    | "--trace" :: rest -> trace := true; parse rest
    | "--json" :: rest -> json := true; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | "--keys-only" :: rest -> keys_only := true; parse rest
    | "--hops" :: h :: rest -> max_hops := parse_hops h; parse rest
    | "--no-vectors" :: rest -> use_vectors := false; parse rest
    | "--as-of" :: v :: rest -> valid_at := Some (parse_as_of v); parse rest
    | "--known-at" :: v :: rest -> known_at := Some (parse_int64 "--known-at" v); parse rest
    | "--type" :: t :: rest -> entity_type := Some t; parse rest
    | "--orn-url" :: u :: rest -> orn_url := Some u; parse rest
    | x :: _ when String.starts_with ~prefix:"-" x -> fail ("unknown flag: " ^ x)
    | x :: rest -> q_parts := x :: !q_parts; parse rest
  in
  parse args;
  let question = String.trim (String.concat " " (List.rev !q_parts)) in
  if question = "" then fail "usage: ufs ask \"<question>\" [--trace] [--json] [--keys-only] [--hops 1..16] [--dir <path> | --url <http://...>]";
  let res =
    match !remote_url with
    | Some base_url ->
        ask_remote ~base_url ~question ~keys_only:!keys_only ~max_hops:!max_hops ~use_vectors:!use_vectors
          ~known_at:!known_at ~valid_at:!valid_at ~entity_type:!entity_type ~orn_url:!orn_url
    | None ->
        with_store !dir (fun store ->
          Semantic_ask.ask ?url:!orn_url ~use_vectors:!use_vectors ~keys_only:!keys_only ~max_hops:!max_hops
            ?known_at:!known_at ?valid_at:!valid_at ?entity_type:!entity_type store ~question)
  in
  match res with Error msg -> fail msg | Ok r -> Ufs_ui.print_result ~trace:!trace ~json:!json r

let cmd_repl args =
  let dir = ref (default_dir ()) and trace = ref false and keys_only = ref false and max_hops = ref 6 and entity_type = ref None in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--trace" :: rest -> trace := true; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | "--keys-only" :: rest -> keys_only := true; parse rest | "--hops" :: h :: rest -> max_hops := parse_hops h; parse rest
    | "--type" :: t :: rest -> entity_type := Some t; parse rest | x :: _ -> fail ("unknown flag: " ^ x)
  in
  parse args;
  with_store !dir (fun store ->
    let sess = Semantic_ask.create_session ?entity_type:!entity_type store in
    let st = Disk_store.stats store in
    Ufs_ui.print_repl_banner ~dir:!dir ~records:st.record_count ~lsn:st.committed_lsn;
    let rec loop () =
      Ufs_ui.print_repl_prompt ();
      match In_channel.input_line stdin with
      | None -> Printf.printf "\n%!"
      | Some line ->
          let q = String.trim line in
          if q = ":quit" || q = ":q" || q = "exit" then ()
          else (
            if q <> "" then (
              match Semantic_ask.ask_session ~keys_only:!keys_only ~max_hops:!max_hops sess ~question:q with
              | Error msg -> Printf.eprintf "error: %s\n%!" msg
              | Ok r -> Ufs_ui.print_result ~trace:!trace ~json:false r);
            loop ())
    in
    loop ())

let cmd_ingest args =
  let dir = ref (default_dir ()) and entity_type = ref "doc" and max_records = ref 10000 in
  let bb_mode = ref false and repo_mode = ref false and include_bb = ref true and with_vectors = ref true in
  let git_commits = ref 40 and bb_branch = ref "botboard" and paths = ref [] in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--type" :: t :: rest -> entity_type := t; parse rest
    | "--max-records" :: n :: rest -> let v = parse_int "--max-records" n in if v <= 0 then fail "--max-records must be positive" else (max_records := v; parse rest)
    | "--bb" :: rest -> bb_mode := true; parse rest
    | "--repo" :: rest -> repo_mode := true; parse rest
    | "--no-bb" :: rest -> include_bb := false; parse rest
    | "--no-vectors" :: rest -> with_vectors := false; parse rest
    | "--git-commits" :: n :: rest -> git_commits := max 0 (parse_int "--git-commits" n); parse rest
    | "--branch" :: b :: rest -> bb_branch := b; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ when String.starts_with ~prefix:"-" x -> fail ("unknown flag: " ^ x) | x :: rest -> paths := x :: !paths; parse rest
  in
  parse args;
  let paths = List.rev !paths in
  if paths = [] then fail "usage: ufs ingest <dir|file|nodes.tsv> [--repo | --bb [--branch botboard]] [--dir <path>] [--type <entity_type>]";
  with_store !dir (fun store ->
    if !repo_mode then
      List.iter (fun repo ->
        Ufs_repo_cmd.run_repo_ingest ~dir:!dir ~include_bb:!include_bb ~bb_branch:!bb_branch
          ~git_commits:!git_commits ~with_vectors:!with_vectors ~max_records:!max_records store ~repo) paths
    else if !bb_mode then
      List.iter (fun repo ->
        match Bb_ingest.ingest_repo ~branch:!bb_branch store ~repo with
        | Error msg -> fail msg
        | Ok s ->
            let st = Disk_store.stats store in
            Printf.printf "Ingested BotBoard history from %s (%d records: %d modules, %d agents, %d cards, %d evidence, %d messages) -> %s (lsn=%Ld)\n%!"
              repo s.total s.modules s.agents s.cards s.evidence s.messages !dir st.committed_lsn) paths
    else
      let tot = List.fold_left (fun acc p -> acc + ingest_path store ~entity_type:!entity_type ~max_records:(!max_records - acc) p) 0 paths in
      let st = Disk_store.stats store in
      Printf.printf "Ingested %d records into %s (committed_lsn=%Ld, total_records=%d)\n%!" tot !dir st.committed_lsn st.record_count)

let cmd_status args =
  let dir = ref (default_dir ()) in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest | _ :: rest -> parse rest
  in
  parse args;
  with_store !dir (fun store ->
    let st = Disk_store.stats store in
    let vecs = Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
    Ufs_ui.print_status ~dir:!dir st (Vector_index.spaces vecs) (Orn_client.is_warm ()))

let cmd_index_vectors args =
  let dir = ref (default_dir ()) and orn_url = ref None in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--orn-url" :: u :: rest -> orn_url := Some u; parse rest | x :: _ -> fail ("unknown flag: " ^ x)
  in
  parse args;
  let ep = match Orn_client.ensure_ready ?url:!orn_url () with Ok e -> e | Error m -> fail m in
  with_store !dir (fun store ->
    let st = Disk_store.stats store in
    let vecs = Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
    let rows = (Walk_index.snapshot (Snapshot_cache.get_walk (Snapshot_cache.create ~max_entries:1 ()) store
      ~known_at:st.committed_lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier).walk).rows in
    let indexed_lsn = match List.find_opt (fun (s : Vector_index.space_stats) -> s.model_id = ep.model) (Vector_index.spaces vecs) with Some s -> s.indexed_up_to_lsn | None -> 0L in
    let pending = List.filter (fun (r : Reconstruct.rel_row) -> r.lsn > indexed_lsn) rows in
    let t0 = Unix.gettimeofday () and done_n = ref 0 and total_p = List.length pending and batch_i = ref 0 in
    let rec chunks acc cur n = function
      | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
      | x :: xs when n >= 32 -> chunks (List.rev cur :: acc) [ x ] 1 xs | x :: xs -> chunks acc (x :: cur) (n + 1) xs
    in
    List.iter (fun batch ->
      incr batch_i;
      let txts = List.map (fun r -> Semantic_bm25.utf8_trunc 280 (Semantic_ask.row_plain_text r)) batch in
      let vs = match Orn_client.embed_batch ep txts with Ok (v, _) -> v | Error m -> fail m in
      let entries = List.map2 (fun (r : Reconstruct.rel_row) vector ->
        { Vector_index.stream = st.stream; entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; field = "text"; vector }) batch vs in
      let max_lsn = List.fold_left (fun m (r : Reconstruct.rel_row) -> max m r.lsn) indexed_lsn batch in
      match Vector_index.upsert_batch vecs ~model_id:ep.model ~dims:ep.dims ~indexed_up_to_lsn:max_lsn entries with
      | Error m -> fail m
      | Ok _ ->
          done_n := !done_n + List.length entries;
          if !batch_i mod 10 = 0 || !done_n = total_p then
            Printf.eprintf "\r[index-vectors] %d / %d (%d%%) · %.0f rec/s%!" !done_n total_p (100 * !done_n / max 1 total_p) (float_of_int !done_n /. max 0.01 (Unix.gettimeofday () -. t0))) (chunks [] [] 0 pending);
    if total_p > 0 then Printf.eprintf "\n%!";
    Printf.printf "Indexed %d new RaBitQ vectors (%s, %dd) in %.2fs -> %s/vectors.rcl\n%!" !done_n ep.model ep.dims (Unix.gettimeofday () -. t0) !dir)

let cmd_model = function
  | "pull" :: rest ->
      let url = ref None in
      let rec parse = function [] -> () | "--url" :: u :: r -> url := Some u; parse r | x :: _ -> fail ("unknown flag: " ^ x) in
      parse rest;
      (match Orn_client.pull_model ?url:!url () with Ok bin -> Printf.printf "Installed ORN-108M semantic engine -> %s\n%!" bin | Error m -> fail m)
  | _ -> fail "usage: ufs model pull [--url <tar.gz>]"

let () =
  match Array.to_list Sys.argv with
  | _ :: "graph" :: rest -> Ufs_repo_cmd.cmd_graph ~default_dir rest
  | _ :: "ask" :: rest -> cmd_ask rest
  | _ :: "repl" :: rest -> cmd_repl rest
  | _ :: "ingest" :: rest -> cmd_ingest rest
  | _ :: "index-vectors" :: rest -> cmd_index_vectors rest
  | _ :: "model" :: rest -> cmd_model rest
  | _ :: "status" :: rest -> cmd_status rest
  | _ :: ("--help" | "-h" | "help") :: _ | [ _ ] | [] -> Ufs_ui.print_usage ()
  | _ :: sub :: _ -> fail ("unknown command: " ^ sub)
