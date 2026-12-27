(* CLI command handlers for repository exploration: repo, map, show, walk, brief. *)

open Recollect

let fail msg = Printf.eprintf "ufs: %s\n%!" msg; exit 1

let with_store dir f =
  match Disk_store.open_store ~dir () with
  | Error msg -> fail ("open_store failed: " ^ msg)
  | Ok store -> Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () -> f store)

let parse_int flag s =
  match int_of_string_opt s with Some n -> n | None -> fail (Printf.sprintf "invalid %s integer: %s" flag s)

let index_pending_vectors ~dir ?orn_url store =
  match Orn_client.ensure_ready ?url:orn_url () with
  | Error msg ->
      Printf.eprintf "ufs: skipping RaBitQ vector indexing (%s)\n%!" msg
  | Ok ep ->
      let st = Disk_store.stats store in
      let vecs = Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
      let rows = (Walk_index.snapshot (Snapshot_cache.get_walk (Snapshot_cache.create ~max_entries:1 ()) store
        ~known_at:st.committed_lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier).walk).rows in
      let indexed_lsn =
        match List.find_opt (fun (s : Vector_index.space_stats) -> s.model_id = ep.model) (Vector_index.spaces vecs) with
        | Some s -> s.indexed_up_to_lsn | None -> 0L
      in
      let pending = List.filter (fun (r : Reconstruct.rel_row) -> r.lsn > indexed_lsn) rows in
      let t0 = Unix.gettimeofday () and done_n = ref 0 and total_p = List.length pending in
      let rec chunks acc cur n = function
        | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
        | x :: xs when n >= 32 -> chunks (List.rev cur :: acc) [ x ] 1 xs
        | x :: xs -> chunks acc (x :: cur) (n + 1) xs
      in
      List.iter (fun batch ->
        let txts = List.map (fun r -> Semantic_bm25.utf8_trunc 280 (Semantic_ask.row_plain_text r)) batch in
        match Orn_client.embed_batch ep txts with
        | Error m -> fail m
        | Ok (vs, _) ->
            let entries = List.map2 (fun (r : Reconstruct.rel_row) vector ->
              { Vector_index.stream = st.stream; entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; field = "text"; vector }) batch vs in
            let max_lsn = List.fold_left (fun m (r : Reconstruct.rel_row) -> max m r.lsn) indexed_lsn batch in
            match Vector_index.upsert_batch vecs ~model_id:ep.model ~dims:ep.dims ~indexed_up_to_lsn:max_lsn entries with
            | Error m -> fail m
            | Ok _ -> done_n := !done_n + List.length entries) (chunks [] [] 0 pending);
      if total_p > 0 then
        Printf.printf "  %s %d RaBitQ vectors (%s, %dd) indexed in %.2fs → %s/vectors.rcl\n%!"
          (Ufs_ui.dim "Vectors:") !done_n ep.model ep.dims (Unix.gettimeofday () -. t0) dir

let run_repo_ingest ~dir ~include_bb ~bb_branch ~git_commits ~with_vectors ~max_records ?orn_url store ~repo =
  let t0 = Unix.gettimeofday () in
  match Repo_ingest.ingest_repo ~include_bb ~bb_branch ~git_commits ~max_records store ~repo with
  | Error msg -> fail msg
  | Ok s ->
      Ufs_repo_ui.print_repo_ingest ~dir s ~elapsed_ms:((Unix.gettimeofday () -. t0) *. 1000.0);
      if with_vectors then index_pending_vectors ~dir ?orn_url store

let cmd_map ~default_dir args =
  let dir = ref (default_dir ()) and json = ref false in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--json" :: rest -> json := true; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ -> fail ("unknown flag: " ^ x)
  in
  parse args;
  with_store !dir (fun store -> Ufs_repo_ui.print_map ~json:!json (Repo_explore.repo_map store))

let parse_range s =
  match String.split_on_char ':' s with
  | [ a; b ] -> (match (int_of_string_opt a, int_of_string_opt b) with Some x, Some y when x > 0 && y >= x -> Some (x, y) | _ -> None)
  | [ a ] -> Option.map (fun x -> (max 1 x, max 1 x + 40)) (int_of_string_opt a)
  | _ -> None

let cmd_show ~default_dir args =
  let dir = ref (default_dir ()) and json = ref false and source_range = ref None and symbol = ref None and q_parts = ref [] in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--json" :: rest -> json := true; parse rest
    | "--symbol" :: s :: rest -> symbol := Some s; parse rest
    | "--source" :: r :: rest when Option.is_some (parse_range r) -> source_range := parse_range r; parse rest
    | "--source" :: rest -> source_range := Some (1, 80); parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ when String.starts_with ~prefix:"-" x -> fail ("unknown flag: " ^ x)
    | x :: rest -> q_parts := x :: !q_parts; parse rest
  in
  parse args;
  let query = String.trim (String.concat " " (List.rev !q_parts)) in
  if query = "" then fail "usage: ufs graph show <key-or-filename> [--source [start:end]] [--symbol <name>] [--dir <store>] [--json]";
  with_store !dir (fun store ->
    match Repo_explore.inspect_node ?source_range:!source_range ?symbol:!symbol store ~query with
    | Error msg -> fail msg | Ok d -> Ufs_repo_ui.print_detail ~json:!json d)

let cmd_walk ~default_dir args =
  let dir = ref (default_dir ()) and json = ref false and depth = ref 2 and limit = ref 40 in
  let direction = ref Graph_walk.Both and edge_kinds = ref [] and q_parts = ref [] in
  let rec parse = function
    | [] -> ()
    | "--dir" :: d :: rest ->
        (match String.lowercase_ascii d with
        | "in" -> direction := Graph_walk.In; parse rest
        | "out" -> direction := Graph_walk.Out; parse rest
        | "both" -> direction := Graph_walk.Both; parse rest
        | _ -> dir := d; parse rest)
    | "--store" :: d :: rest -> dir := d; parse rest
    | "--depth" :: n :: rest -> depth := max 1 (min 8 (parse_int "--depth" n)); parse rest
    | "--limit" :: n :: rest -> limit := max 1 (parse_int "--limit" n); parse rest
    | "--edge" :: e :: rest -> edge_kinds := e :: !edge_kinds; parse rest
    | "--json" :: rest -> json := true; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ when String.starts_with ~prefix:"-" x -> fail ("unknown flag: " ^ x)
    | x :: rest -> q_parts := x :: !q_parts; parse rest
  in
  parse args;
  let query = String.trim (String.concat " " (List.rev !q_parts)) in
  if query = "" then fail "usage: ufs graph walk <key-or-filename> [--depth N] [--dir in|out|both] [--edge <kind>] [--store <store>] [--json]";
  with_store !dir (fun store ->
    match Repo_explore.walk_node ~depth:!depth ~direction:!direction ~edge_kinds:(List.rev !edge_kinds) ~limit:!limit store ~query with
    | Error msg -> fail msg | Ok w -> Ufs_repo_ui.print_walk ~json:!json w)

let cmd_find ~default_dir args =
  let dir = ref (default_dir ()) and json = ref false and limit = ref 10 and entity_type = ref None and q_parts = ref [] in
  let rec parse = function
    | [] -> ()
    | "--dir" :: d :: rest -> dir := d; parse rest
    | "--type" :: t :: rest -> entity_type := Some t; parse rest
    | "--limit" :: n :: rest -> limit := max 1 (parse_int "--limit" n); parse rest
    | "--json" :: rest -> json := true; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ when String.starts_with ~prefix:"-" x -> fail ("unknown flag: " ^ x)
    | x :: rest -> q_parts := x :: !q_parts; parse rest
  in
  parse args;
  let query = String.trim (String.concat " " (List.rev !q_parts)) in
  if query = "" then fail "usage: ufs graph find \"<query>\" [--type <entity_type>] [--limit N] [--dir <store>] [--json]";
  with_store !dir (fun store ->
    let hits = Repo_explore.search_repo ?entity_type:!entity_type ~limit:!limit store ~query in
    Ufs_repo_ui.print_search ~json:!json ~query hits)

let cmd_brief ~default_dir args =
  let dir = ref (default_dir ()) and json = ref false and hops = ref 4 and orn_url = ref None in
  let rec parse = function
    | [] -> () | "--dir" :: d :: rest -> dir := d; parse rest | "--json" :: rest -> json := true; parse rest
    | "--hops" :: n :: rest -> hops := max 1 (min 16 (parse_int "--hops" n)); parse rest
    | "--orn-url" :: u :: rest -> orn_url := Some u; parse rest
    | "--color" :: rest -> Ufs_ui.color_enabled := true; parse rest
    | "--no-color" :: rest -> Ufs_ui.color_enabled := false; parse rest
    | x :: _ -> fail ("unknown flag: " ^ x)
  in
  parse args;
  with_store !dir (fun store ->
    match Repo_explore.repo_brief ?url:!orn_url ~hops:!hops store with
    | Error msg -> fail msg | Ok b -> Ufs_repo_ui.print_brief ~json:!json b)

let print_graph_usage () =
  Printf.printf "Usage: ufs graph <subcommand> [options]\n  ufs graph map [--dir <store>] [--json]\n  ufs graph find \"<query>\" [--type <t>] [--limit N] [--dir <store>] [--json]\n  ufs graph show <key-or-file> [--source [start:end]] [--symbol <name>] [--dir <store>] [--json]\n  ufs graph walk <key-or-file> [--depth N] [--dir in|out|both] [--edge <kind>] [--store <dir>] [--json]\n  ufs graph brief [--dir <store>] [--hops N] [--json]\n%!"

let cmd_graph ~default_dir = function
  | "map" :: rest -> cmd_map ~default_dir rest
  | "find" :: rest -> cmd_find ~default_dir rest
  | "show" :: rest -> cmd_show ~default_dir rest
  | "walk" :: rest -> cmd_walk ~default_dir rest
  | "brief" :: rest -> cmd_brief ~default_dir rest
  | ("--help" | "-h" | "help") :: _ | [] -> print_graph_usage ()
  | sub :: _ -> fail ("unknown 'ufs graph' subcommand: " ^ sub ^ " (try 'ufs graph --help')")
