(* Repository knowledge-graph ingestor for UFS.
   Indexes source modules, interface contracts, tests, docs, proposals, git
   commit history, and BotBoard history into one bitemporal Recollect graph. *)

open Http_json

type summary = {
  repo_name : string; contracts : int; code_files : int; tests : int;
  doc_chunks : int; proposals : int; edges : int; git_commits : int;
  bb_records : int; total_appended : int;
}

let ( let* ) = Result.bind

let ignored_dir b =
  match b with
  | ".git" | "_build" | ".uf" | "node_modules" | "target" | ".ufs" | ".mypy_cache"
  | ".ruff_cache" | "__pycache__" | "raft-rs-target" | "dist" | "build"
  | "fonts" | "book" | "charts" | "site" | "fixtures" | ".venv" | "venv" -> true
  | _ -> false

let is_ignored_rel rel =
  let l = String.lowercase_ascii rel in
  let b = Filename.basename l in
  String.starts_with ~prefix:".botboard/bundle/" l || String.starts_with ~prefix:"site/book/" l
  || String.starts_with ~prefix:"site/fonts/" l || String.starts_with ~prefix:"_site/" l
  || b = "license" || b = "license.txt" || b = "license.md"
  || String.ends_with ~suffix:"-license.txt" b || String.ends_with ~suffix:".min.js" b || String.ends_with ~suffix:".min.css" b

let is_doc_ext ext =
  match String.lowercase_ascii ext with ".md" | ".txt" | ".rst" -> true | _ -> false

let rec collect_repo_files ~root acc dir =
  if not (Sys.file_exists dir) then acc
  else if Sys.is_directory dir then
    let b = Filename.basename dir in
    if dir <> root && ignored_dir b then acc
    else
      let entries = try Sys.readdir dir |> Array.to_list |> List.sort compare with _ -> [] in
      List.fold_left (fun a f -> collect_repo_files ~root a (Filename.concat dir f)) acc entries
  else
    let prefix = root ^ "/" in
    let rel = if String.starts_with ~prefix dir then String.sub dir (String.length prefix) (String.length dir - String.length prefix) else Filename.basename dir in
    if is_ignored_rel rel then acc
    else
      let ext = Filename.extension rel in
      if Repo_parse.is_code_ext ext || is_doc_ext ext || Filename.basename rel = "project.json" then (rel, dir) :: acc else acc

let strip_trailing_slashes p =
  let i = ref (String.length p) in
  while !i > 1 && p.[!i - 1] = '/' do decr i done;
  String.sub p 0 !i

let mk_ref ~stream ~kind ~target_type ~target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = stream; target_type; target_key; target_rev = None }

let dedup_refs refs =
  let seen = Hashtbl.create 16 and out = ref [] in
  List.iter (fun (r : Frame.ref_edge) ->
    let k = (r.edge_kind, r.target_type, r.target_key) in
    if not (Hashtbl.mem seen k) then (Hashtbl.add seen k (); out := r :: !out)) refs;
  List.rev !out

let read_file_capped ~max_bytes path =
  try In_channel.with_open_bin path (fun ic ->
    let len = min max_bytes (try in_channel_length ic with _ -> max_bytes) in
    really_input_string ic len)
  with _ -> ""

let is_proposal_path rel =
  let l = String.lowercase_ascii rel in
  String.starts_with ~prefix:"proposals/" l || String.starts_with ~prefix:"docs/proposals/" l

let is_example_path rel =
  let l = String.lowercase_ascii rel in
  String.starts_with ~prefix:"examples/" l || String.starts_with ~prefix:"example/" l

let classify_file rel =
  let ext = String.lowercase_ascii (Filename.extension rel) in
  if is_example_path rel && Repo_parse.is_code_ext ext then `Example
  else if Repo_parse.is_test_path rel && Repo_parse.is_code_ext ext then `Test
  else if Repo_parse.is_contract_path rel && (ext = ".mli" || Filename.basename rel = "project.json") then `Contract
  else if Repo_parse.is_code_ext ext then `Code
  else if is_proposal_path rel then `Proposal
  else if Repo_parse.is_contract_path rel then `Contract_doc
  else `Doc

let jstr_list xs = JArray (List.map (fun s -> JString (Semantic_bm25.sanitize_utf8 s)) xs)

let has_git_branch ~repo ~branch =
  Sys.command (Printf.sprintf "git -C %s rev-parse --verify --quiet %s >/dev/null 2>&1" (Filename.quote repo) (Filename.quote branch)) = 0

let norm_rel_join base rel_imp =
  let parts = (if base = "." || base = "" then [] else String.split_on_char '/' base) @ String.split_on_char '/' rel_imp in
  let rec go acc = function
    | [] -> String.concat "/" (List.rev acc)
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> go (match acc with _ :: tl -> tl | [] -> []) rest
    | x :: rest -> go (x :: acc) rest
  in go [] parts

let ingest_repo ?(include_bb = true) ?(bb_branch = "botboard") ?(git_commits = 40) ?(max_records = 25000) store ~repo =
  if not (Sys.file_exists repo) || not (Sys.is_directory repo) then
    Error ("repository directory not found: " ^ repo)
  else
    let root = strip_trailing_slashes repo in
    let repo_name = Filename.basename root and stream = (Disk_store.stats store).stream in
    let files = List.rev (collect_repo_files ~root [] root) in
    let mod_to_target : (string, string * string) Hashtbl.t = Hashtbl.create 256 in
    let path_to_type : (string, string) Hashtbl.t = Hashtbl.create 512 in
    let mli_for_ml : (string, string) Hashtbl.t = Hashtbl.create 128 in
    let mli_purpose : (string, string) Hashtbl.t = Hashtbl.create 128 in
    let entrypoints = ref [] in
    List.iter (fun (rel, abs_path) ->
      let kind = classify_file rel in
      let et = match kind with
        | `Contract -> "contract" | `Test -> "test" | `Code -> "code" | `Example -> "example"
        | `Proposal -> "proposal" | `Contract_doc -> "contract" | `Doc -> "doc"
      in
      Hashtbl.replace path_to_type rel et;
      if kind = `Code || kind = `Contract then (
        let m = String.lowercase_ascii (Repo_parse.module_name_of_path rel) in
        if m <> "" then
          match (Hashtbl.find_opt mod_to_target m, kind) with
          | None, _ -> Hashtbl.replace mod_to_target m (et, rel)
          | Some ("code", _), `Contract -> Hashtbl.replace mod_to_target m ("contract", rel)
          | _ -> ());
      if Filename.check_suffix rel ".mli" then (
        let ml = String.sub rel 0 (String.length rel - 1) in
        Hashtbl.replace mli_for_ml ml rel;
        let s = Repo_parse.analyze ~path:rel ~content:(read_file_capped ~max_bytes:8192 abs_path) in
        if s.purpose <> "" then Hashtbl.replace mli_purpose rel s.purpose);
      if Repo_parse.is_entrypoint_path rel then entrypoints := (et, rel) :: !entrypoints
    ) files;

    let seq = ref 0 and total_appended = ref 0 and edge_count = ref 0 in
    let n_contracts = ref 0 and n_code = ref 0 and n_tests = ref 0 and n_docs = ref 0 and n_props = ref 0 in
    let now_base = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
    let append_node ~ctr ~entity_type ~key ~title ~text ?(extra = []) ~refs () =
      if !total_appended >= max_records then Ok ()
      else
        let refs = dedup_refs refs in
        let payload = json_to_string (JObject (
          [ ("title", JString (Semantic_bm25.sanitize_utf8 title));
            ("text", JString (Semantic_bm25.sanitize_utf8 text)) ] @ extra)) in
        match Disk_store.get_key store ~entity_type ~key with
        | Some f when f.Frame.kind = Frame.Live && f.payload = payload && f.refs = refs -> incr ctr; Ok ()
        | _ ->
            incr seq;
            let ts = Int64.add now_base (Int64.of_int !seq) in
            let inp : Disk_store.append_input = {
              request_id = Printf.sprintf "repo-ingest-%Ld-%d" now_base !seq;
              commit_ts_ms = ts; valid_from_ms = ts; valid_to_ms = None;
              entity_type; key; kind = Frame.Live; schema = "repo@1"; author = "ufs-repo";
              basis = []; refs; payload; expected_rev = None; expected_lsn = None;
            } in
            match Disk_store.append store inp with
            | Disk_store.Committed _ -> incr ctr; incr total_appended; edge_count := !edge_count + List.length refs; Ok ()
            | Disk_store.Rejected msg -> Error ("repo_ingest rejected: " ^ msg)
            | Disk_store.Unresolved { reason; _ } -> Error ("repo_ingest unresolved: " ^ reason)
    in
    let resolve_dep_ref ~from_rel ~edge_kind dep =
      if String.starts_with ~prefix:"." dep then
        let joined = norm_rel_join (Filename.dirname from_rel) dep in
        let cands = [ joined; joined ^ ".ts"; joined ^ ".tsx"; joined ^ ".js"; joined ^ ".mjs"; joined ^ "/index.ts"; joined ^ "/index.tsx" ] in
        List.find_map (fun c ->
          Option.map (fun et -> mk_ref ~stream ~kind:edge_kind ~target_type:et ~target_key:c) (Hashtbl.find_opt path_to_type c)) cands
      else
        let b = Filename.basename (String.lowercase_ascii dep) in
        let stem = try Filename.chop_extension b with _ -> b in
        Option.map (fun (et, tgt) -> mk_ref ~stream ~kind:edge_kind ~target_type:et ~target_key:tgt) (Hashtbl.find_opt mod_to_target stem)
    in
    let is_generic_base b =
      match String.lowercase_ascii b with
      | "project.json" | "readme.md" | "main.ml" | "main.py" | "index.ts" | "index.js" | "dune" -> true | _ -> false
    in
    let scan_doc_code_refs ~text =
      let refs = ref [] in
      Hashtbl.iter (fun rel et ->
        if (et = "code" || et = "contract") && List.length !refs < 6 then (
          let base = Filename.basename rel and mname = Repo_parse.module_name_of_path rel in
          if Repo_parse.contains_sub ~sub:rel text
             || (not (is_generic_base base) && String.length base >= 6 && Repo_parse.contains_sub ~sub:base text)
             || (not (is_generic_base base) && String.length mname >= 5 && String.contains mname '_' && Repo_parse.contains_sub ~sub:mname text)
          then refs := mk_ref ~stream ~kind:"documents" ~target_type:et ~target_key:rel :: !refs)) path_to_type;
      List.sort (fun (a : Frame.ref_edge) b -> compare (a.target_type, a.target_key) (b.target_type, b.target_key)) !refs
    in
    let rec iter_ok f = function [] -> Ok () | x :: xs -> let* () = f x in iter_ok f xs in
    let readme_preview = ref "" and readme_first_key = ref None and top_contracts = ref [] in
    let* () = iter_ok (fun (rel, abs_path) ->
      let content = read_file_capped ~max_bytes:131_072 abs_path and kind = classify_file rel in
      match kind with
      | `Contract when Filename.basename rel = "project.json" ->
          let text = Semantic_bm25.utf8_trunc 600 (Semantic_bm25.normalize_ws content) in
          top_contracts := ("contract", rel) :: !top_contracts;
          append_node ~ctr:n_contracts ~entity_type:"contract" ~key:rel ~title:(Printf.sprintf "Contract %s (project configuration)" rel)
            ~text ~extra:[ ("path", JString rel); ("lang", JString "json") ] ~refs:[] ()
      | `Contract | `Code | `Test | `Example ->
          let is_contract = kind = `Contract and is_test = kind = `Test and is_example = kind = `Example in
          let et = match kind with `Contract -> "contract" | `Test -> "test" | `Example -> "example" | _ -> "code" in
          let s = Repo_parse.analyze ~path:rel ~content in
          let contract_purpose = Option.bind (Hashtbl.find_opt mli_for_ml rel) (Hashtbl.find_opt mli_purpose) in
          let title = Printf.sprintf "%s %s (%s)" (if is_contract then "Contract" else if is_test then "Test" else if is_example then "Example" else "Code") rel s.module_name in
          let text = Repo_parse.format_concise_text ?contract_purpose ~is_example ~rel_path:rel ~is_contract ~is_test s in
          let impl_ref = match Hashtbl.find_opt mli_for_ml rel with Some mli -> [ mk_ref ~stream ~kind:"implements" ~target_type:"contract" ~target_key:mli ] | None -> [] in
          let dep_edge = if is_test then "verifies" else "imports" in
          let dep_refs = List.filter_map (fun d -> match resolve_dep_ref ~from_rel:rel ~edge_kind:dep_edge d with Some r when r.target_key <> rel -> Some r | _ -> None) s.deps in
          let test_target_ref =
            if not is_test then []
            else
              let stem = String.lowercase_ascii (Repo_parse.module_name_of_path rel) in
              let stripped =
                if String.starts_with ~prefix:"test_" stem then String.sub stem 5 (String.length stem - 5)
                else if String.ends_with ~suffix:"_test" stem then String.sub stem 0 (String.length stem - 5) else ""
              in
              if stripped = "" then [] else match Hashtbl.find_opt mod_to_target stripped with Some (tet, tkey) when tkey <> rel -> [ mk_ref ~stream ~kind:"verifies" ~target_type:tet ~target_key:tkey ] | _ -> []
          in
          let sym_lines = List.map (fun (k, ln) -> Printf.sprintf "%s:%d" k ln) s.export_lines in
          let extra = [
            ("path", JString rel); ("lang", JString s.lang); ("module", JString s.module_name);
            ("lines", JInt (Int64.of_int s.line_count)); ("purpose", JString (Semantic_bm25.sanitize_utf8 (if s.purpose <> "" then s.purpose else Option.value ~default:"" contract_purpose)));
            ("exports", jstr_list s.exports); ("symbol_lines", jstr_list sym_lines);
            ("routes", jstr_list s.routes); ("errors", jstr_list s.errors);
            ("deps", jstr_list s.deps); ("test_cases", jstr_list s.test_cases);
          ] in
          if is_contract && List.length !top_contracts < 12 then top_contracts := ("contract", rel) :: !top_contracts;
          let ctr = if is_contract then n_contracts else if is_test then n_tests else n_code in
          append_node ~ctr ~entity_type:et ~key:rel ~title ~text ~extra ~refs:(impl_ref @ test_target_ref @ dep_refs) ()
      | `Doc | `Contract_doc | `Proposal ->
          let et = match kind with `Contract_doc -> "contract" | `Proposal -> "proposal" | _ -> "doc" in
          let ctr = match kind with `Contract_doc -> n_contracts | `Proposal -> n_props | _ -> n_docs in
          let is_root_readme = String.lowercase_ascii rel = "readme.md" in
          if is_root_readme && !readme_preview = "" then readme_preview := Semantic_bm25.utf8_trunc 420 (Semantic_bm25.clean_prose content);
          let secs = Semantic_bm25.split_markdown_chunks ~base_key:rel ~max_c:720 ~overlap:100 content in
          let prev = ref None in
          iter_ok (fun (sk, stitle, sbody) ->
            if is_root_readme && !readme_first_key = None then readme_first_key := Some (et, sk);
            let seq_ref = match !prev with None -> [] | Some pk -> [ mk_ref ~stream ~kind:"next_section" ~target_type:et ~target_key:pk ] in
            let* () = append_node ~ctr ~entity_type:et ~key:sk ~title:stitle ~text:sbody ~extra:[ ("path", JString rel); ("lang", JString "markdown") ] ~refs:(seq_ref @ scan_doc_code_refs ~text:sbody) () in
            prev := Some sk; Ok ()) secs
    ) files in
    let readme_ref = match !readme_first_key with Some (et, k) -> [ mk_ref ~stream ~kind:"documented_by" ~target_type:et ~target_key:k ] | None -> [] in
    let ov_refs =
      readme_ref
      @ List.map (fun (et, k) -> mk_ref ~stream ~kind:"entrypoint" ~target_type:et ~target_key:k) (List.filteri (fun i _ -> i < 12) (List.rev !entrypoints))
      @ List.map (fun (et, k) -> mk_ref ~stream ~kind:"specifies" ~target_type:et ~target_key:k) (List.filteri (fun i _ -> i < 10) (List.rev !top_contracts))
    in
    let ov_text = Printf.sprintf "%s repository overview: %s Contains %d contracts, %d source modules, %d tests, and %d doc sections."
      repo_name !readme_preview !n_contracts !n_code !n_tests !n_docs in
    let dummy_ctr = ref 0 in
    let* () = append_node ~ctr:dummy_ctr ~entity_type:"repo" ~key:"overview"
      ~title:(Printf.sprintf "Repository %s Overview" repo_name) ~text:ov_text
      ~extra:[ ("repo", JString repo_name); ("root", JString root) ] ~refs:ov_refs () in
    let* bb_records =
      if include_bb && has_git_branch ~repo:root ~branch:bb_branch then
        match Bb_ingest.ingest_repo ~branch:bb_branch store ~repo:root with Ok s -> Ok s.total | Error _ -> Ok 0
      else Ok 0
    in
    let* git_added = Repo_git.ingest_git_history ~limit:git_commits store ~repo:root in
    Ok { repo_name; contracts = !n_contracts; code_files = !n_code; tests = !n_tests;
         doc_chunks = !n_docs; proposals = !n_props; edges = !edge_count;
         git_commits = git_added; bb_records; total_appended = !total_appended + bb_records + git_added }
