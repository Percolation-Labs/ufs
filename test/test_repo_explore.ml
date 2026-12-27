(* Unit tests for repository graph ingestion and coding-agent explorer primitives. *)

open Recollect

let failf fmt = Printf.ksprintf failwith fmt
let assert_true msg b = if not b then failf "assertion failed: %s" msg

let mk_tmp () =
  let d = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "ufs-repo-test-%d-%d" (Unix.getpid ()) (Random.int 999999)) in
  Unix.mkdir d 0o755; d

let write_file path content =
  let dir = Filename.dirname path in
  let rec mkdir_p p =
    if not (Sys.file_exists p) then (mkdir_p (Filename.dirname p); Unix.mkdir p 0o755)
  in
  mkdir_p dir;
  Out_channel.with_open_bin path (fun oc -> output_string oc content)

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (
      Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p);
      Unix.rmdir p)
    else Sys.remove p

let test_repo_parse_and_explore () =
  let repo = mk_tmp () and store_dir = mk_tmp () in
  Fun.protect ~finally:(fun () -> rm_rf repo; rm_rf store_dir) (fun () ->
    write_file (Filename.concat repo "README.md") "# DemoRepo\n\nA deterministic workflow service.\n\nSee `lib/engine.mli` and `lib/http_api.ml`.\n";
    write_file (Filename.concat repo "lib/engine.mli")
      "(** Core workflow execution contract with retry leases. *)\nval run : string -> (string, string) result\n";
    write_file (Filename.concat repo "lib/engine.ml")
      "let run job =\n  if job = \"\" then Error \"empty job id\"\n  else Ok job\n";
    write_file (Filename.concat repo "web/util.ts")
      "// Shared formatter helpers.\nexport function fmt(x: string) { return x; }\n";
    write_file (Filename.concat repo "web/app.ts")
      "// Entry web component.\nimport { fmt } from './util';\nexport function render() { return fmt('ok'); }\n";
    write_file (Filename.concat repo "lib/http_api.ml")
      "(* HTTP router serving /v1/jobs and /v1/status endpoints. *)\nopen Engine\nlet route = function\n  | \"/v1/jobs\" -> Engine.run \"x\"\n  | _ -> Error (\"field '\" ^ \"route\")\n";
    write_file (Filename.concat repo "bin/main.ml")
      "(* CLI entrypoint for DemoRepo. *)\nlet main () = ignore (Http_api.route \"/v1/jobs\")\n";
    write_file (Filename.concat repo "test/test_engine.ml")
      "(* Regression tests for Engine.run. *)\nlet test_empty_job () = ignore (Engine.run \"\")\n";
    (* Ignored directory should never be ingested *)
    write_file (Filename.concat repo ".uf/app/generated.ml") "let ignored = 1\n";

    let store = match Disk_store.open_store ~dir:store_dir () with Ok s -> s | Error m -> failf "open: %s" m in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let sum = match Repo_ingest.ingest_repo ~include_bb:false store ~repo with Ok s -> s | Error m -> failf "ingest: %s" m in
      assert_true "contracts >= 1" (sum.contracts >= 1);
      assert_true "code >= 3" (sum.code_files >= 3);
      assert_true "tests >= 1" (sum.tests >= 1);
      assert_true "edges >= 4" (sum.edges >= 4);

      let m = Repo_explore.repo_map store in
      assert_true "map has implemented contract" (m.implemented_contracts >= 1);
      assert_true "map has entrypoints" (List.exists (fun (h : Repo_explore.hub_info) -> h.key = "bin/main.ml") m.entrypoints);
      assert_true "map has failure hotspots" (m.failure_hotspots <> []);

      let hits = Repo_explore.search_repo ~entity_type:"code" ~limit:5 store ~query:"/v1/jobs HTTP router" in
      assert_true "find locates http_api.ml" (List.exists (fun (h : Repo_explore.search_hit) -> h.key = "lib/http_api.ml") hits);

      let det = match Repo_explore.inspect_node ~symbol:"run" store ~query:"engine.ml" with Ok d -> d | Error m -> failf "inspect: %s" m in
      assert_true "inspect implements contract" (List.exists (fun (l : Repo_explore.edge_link) -> l.edge_kind = "implements" && l.peer_key = "lib/engine.mli") det.outgoing);
      assert_true "inspect extracts error surface" (List.mem "empty job id" det.errors);
      assert_true "ml inherits mli contract purpose" (Repo_parse.contains_sub ~sub:"retry leases" det.text);
      assert_true "symbol source excerpt returned" (List.exists (fun (_, line) -> Repo_parse.contains_sub ~sub:"let run job" line) det.source_excerpt);

      let det_http = match Repo_explore.inspect_node store ~query:"http_api.ml" with Ok d -> d | Error m -> failf "inspect http: %s" m in
      assert_true "bare comment route extracted" (List.mem "/v1/status" det_http.routes);
      assert_true "noisy quote fragment filtered" (not (List.mem "field '" det_http.errors));

      let det_ts = match Repo_explore.inspect_node store ~query:"web/app.ts" with Ok d -> d | Error m -> failf "inspect ts: %s" m in
      assert_true "ts relative import resolved" (List.exists (fun (l : Repo_explore.edge_link) -> l.edge_kind = "imports" && l.peer_key = "web/util.ts") det_ts.outgoing);

      let w = match Repo_explore.walk_node ~depth:1 ~direction:Graph_walk.In store ~query:"engine.mli" with Ok w -> w | Error m -> failf "walk: %s" m in
      assert_true "walk finds test verifies edge" (List.exists (fun (e : Reconstruct.graph_edge) -> e.edge_kind = "verifies" && e.src_key = "test/test_engine.ml") w.edges);
      assert_true "walk finds http_api imports edge" (List.exists (fun (e : Reconstruct.graph_edge) -> e.edge_kind = "imports" && e.src_key = "lib/http_api.ml") w.edges);

      (* Ignored .uf directory must not appear *)
      assert_true "ignored .uf absent" (Result.is_error (Repo_explore.inspect_node store ~query:"generated.ml"));

      (* Idempotent second ingest appends 0 records *)
      let sum2 = match Repo_ingest.ingest_repo ~include_bb:false store ~repo with Ok s -> s | Error m -> failf "reingest: %s" m in
      assert_true "re-ingest is idempotent" (sum2.total_appended = 0)))

let () =
  Random.self_init ();
  test_repo_parse_and_explore ();
  Printf.printf "test_repo_explore: ok\n%!"
