(* Terminal ANSI rendering for repository explorer commands: map, show, walk, brief. *)

open Recollect
open Ufs_ui

let print_repo_ingest ~dir (s : Repo_ingest.summary) ~elapsed_ms =
  Printf.printf "\n%s %s %s %s\n"
    (bgreen "✓ Indexed repository") (bold s.repo_name) (dim "→") (cyan dir);
  Printf.printf "  %s %d contracts · %d code · %d tests · %d doc chunks · %d commits · %d bb records\n"
    (dim "Nodes:") s.contracts s.code_files s.tests s.doc_chunks s.git_commits s.bb_records;
  Printf.printf "  %s %d typed edges · %d records written in %.0f ms\n%!"
    (dim "Graph:") s.edges s.total_appended elapsed_ms

let print_map ~json (m : Repo_explore.map_report) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Repo_explore.map_to_json m))
  else begin
    Printf.printf "\n%s %s %s\n" (bcyan "Graph Map") (bold m.repo_name)
      (dim (Printf.sprintf "(%d nodes · %d edges · lsn=%Ld)" m.node_count m.edge_count m.committed_lsn));
    let ec_s = String.concat (dim " · ") (List.map (fun (k, v) -> cyan k ^ "=" ^ bold (string_of_int v)) m.entity_counts) in
    Printf.printf "  %s  %s\n" (dim "Types:") ec_s;
    let ed_s = String.concat (dim " · ") (List.map (fun (k, v) -> magenta k ^ "=" ^ string_of_int v) (List.filteri (fun i _ -> i < 8) m.edge_counts)) in
    Printf.printf "  %s  %s\n" (dim "Edges:") ed_s;
    if m.code_count > 0 || m.contracts_count > 0 then
      Printf.printf "  %s  %d code files · %d contracts (%d explicit .ml→.mli pairs) · %d test suites\n"
        (dim "Shape:") m.code_count m.contracts_count m.implemented_contracts m.tests_count;
    if m.entrypoints <> [] then (
      Printf.printf "\n  %s\n" (bold "Entrypoints");
      List.iter (fun (h : Repo_explore.hub_info) ->
        Printf.printf "  %s %-36s %s %s\n"
          (dim "›") (bcyan (h.entity_type ^ ":" ^ h.key))
          (dim (Printf.sprintf "(in=%d out=%d)" h.in_degree h.out_degree)) (dim h.summary)) m.entrypoints);
    if m.core_hubs <> [] then (
      Printf.printf "\n  %s\n" (bold "Core Architectural Hubs (by in-degree)");
      List.iter (fun (h : Repo_explore.hub_info) ->
        Printf.printf "  %s %-36s %s %s\n"
          (dim "●") (green (h.entity_type ^ ":" ^ h.key))
          (dim (Printf.sprintf "(in=%d out=%d)" h.in_degree h.out_degree)) (dim h.summary)) m.core_hubs);
    if m.failure_hotspots <> [] then (
      Printf.printf "\n  %s\n" (bold "Failure & Error Surfaces");
      List.iter (fun (node, errs) ->
        Printf.printf "  %s %-36s %s\n"
          (yellow "!") (cyan node)
          (dim (String.concat "; " (List.filteri (fun i _ -> i < 4) errs)))) m.failure_hotspots);
    Printf.printf "\n%!"
  end

let print_detail ~json (d : Repo_explore.node_detail) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Repo_explore.detail_to_json d))
  else begin
    Printf.printf "\n%s %s %s\n"
      (bcyan (d.entity_type ^ ":" ^ d.key))
      (dim (Printf.sprintf "(r%Ld@%Ld · %d rev%s)" d.rev d.lsn d.history_count (if d.history_count = 1 then "" else "s")))
      (if d.lang <> "" then dim (Printf.sprintf "[%s · %d lines]" d.lang d.lines) else "");
    if d.title <> "" then Printf.printf "  %s %s\n" (dim "Title:") (bold d.title);
    if d.text <> "" then Printf.printf "  %s %s\n" (dim "Summary:") d.text;
    if d.routes <> [] then Printf.printf "  %s %s\n" (dim "Routes: ") (byellow (String.concat ", " d.routes));
    if d.exports <> [] then (
      let ex_s =
        if d.symbol_lines <> [] then
          String.concat ", " (List.map (fun (k, ln) -> Printf.sprintf "%s:%d" k ln) (List.filteri (fun i _ -> i < 14) d.symbol_lines))
        else String.concat ", " d.exports
      in
      Printf.printf "  %s %s\n" (dim "Exports:") (green ex_s));
    if d.test_cases <> [] then Printf.printf "  %s %s\n" (dim "Checks: ") (cyan (String.concat ", " d.test_cases));
    if d.errors <> [] then Printf.printf "  %s %s\n" (dim "Errors: ") (red (String.concat "; " d.errors));
    if d.source_excerpt <> [] then (
      Printf.printf "\n  %s\n" (bold "Source");
      List.iter (fun (ln, txt) ->
        Printf.printf "  %s %s %s\n" (dim (Printf.sprintf "%4d" ln)) (dim "│") txt) d.source_excerpt);
    if d.outgoing <> [] then (
      Printf.printf "\n  %s (%d)\n" (bold "Outgoing Edges") (List.length d.outgoing);
      List.iter (fun (l : Repo_explore.edge_link) ->
        Printf.printf "    %s %-14s %-34s %s\n"
          (dim "→") (magenta l.edge_kind) (cyan (l.peer_type ^ ":" ^ l.peer_key)) (dim l.peer_summary)) d.outgoing);
    if d.incoming <> [] then (
      Printf.printf "\n  %s (%d)\n" (bold "Incoming Edges (Callers / Tests / Docs / BB)") (List.length d.incoming);
      List.iter (fun (l : Repo_explore.edge_link) ->
        Printf.printf "    %s %-14s %-34s %s\n"
          (dim "←") (magenta l.edge_kind) (cyan (l.peer_type ^ ":" ^ l.peer_key)) (dim l.peer_summary)) d.incoming);
    Printf.printf "\n%!"
  end

let print_walk ~json (w : Graph_walk.expand_result) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Repo_explore.walk_to_json w))
  else begin
    let seed_s = match w.seed with Some s -> s.entity_type ^ ":" ^ s.key | None -> "<none>" in
    Printf.printf "\n%s %s %s\n"
      (bcyan "Walk") (bold seed_s)
      (dim (Printf.sprintf "(dir=%s · depth=%d · %d nodes · %d edges%s)"
              (Graph_walk.direction_to_string w.direction) w.max_depth
              (List.length w.nodes) (List.length w.edges) (if w.truncated then " · truncated" else "")));
    List.iter (fun (e : Reconstruct.graph_edge) ->
      Printf.printf "  %s %s %s %s\n"
        (cyan (e.src_type ^ ":" ^ e.src_key)) (dim "──")
        (magenta e.edge_kind ^ dim "──▶")
        (green (e.dst_type ^ ":" ^ e.dst_key))) w.edges;
    Printf.printf "\n%!"
  end

let print_search ~json ~query (hits : Repo_explore.search_hit list) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Repo_explore.search_to_json ~query hits))
  else begin
    Printf.printf "\n%s %s %s\n" (bcyan "Find") (bold query) (dim (Printf.sprintf "(%d hits)" (List.length hits)));
    List.iteri (fun i (h : Repo_explore.search_hit) ->
      Printf.printf "  %s %s %-36s %s %s\n"
        (dim (Printf.sprintf "%2d." (i + 1))) (via_badge h.via)
        (bcyan (h.entity_type ^ ":" ^ h.key))
        (dim (Printf.sprintf "(in=%d out=%d)" h.in_degree h.out_degree))
        (dim h.summary);
      if h.routes <> [] then
        Printf.printf "      %s %s\n" (dim "routes:") (byellow (String.concat ", " h.routes));
      if h.errors <> [] then
        Printf.printf "      %s %s\n" (dim "errors:") (red (String.concat "; " (List.filteri (fun j _ -> j < 3) h.errors)))) hits;
    Printf.printf "\n%!"
  end

let print_brief ~json (b : Repo_explore.brief_report) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Repo_explore.brief_to_json b))
  else begin
    print_map ~json:false b.map;
    Printf.printf "%s\n" (bcyan "Grounded Graph Brief (via local ORN-108M)");
    List.iter (fun (p : Repo_explore.brief_probe) ->
      let r = p.result in
      Printf.printf "\n  %s %s  %s  %s\n"
        (bold p.topic) (status_badge r.status) (cert_bar r.certainty)
        (dim (Printf.sprintf "(%.0f ms)" r.elapsed_ms));
      let keys_s =
        String.concat (dim " → ")
          (List.map (fun (w : Semantic_ask.witness) -> bcyan (w.entity_type ^ ":" ^ w.key)) r.witnesses)
      in
      Printf.printf "  %s %s\n" (dim "Witnesses:") keys_s;
      List.iter (fun (w : Semantic_ask.witness) ->
        Printf.printf "  %s %s %s\n" (dim "│") (cyan (w.entity_type ^ ":" ^ w.key))
          (dim (Semantic_bm25.utf8_trunc 160 w.text))) r.witnesses) b.probes;
    Printf.printf "\n%!"
  end
