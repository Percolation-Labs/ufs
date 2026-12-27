(* Types and JSON encoders for Repo_explore. *)

open Http_json

type hub_info = {
  entity_type : string;
  key : string;
  in_degree : int;
  out_degree : int;
  summary : string;
}

type map_report = {
  repo_name : string;
  committed_lsn : int64;
  node_count : int;
  edge_count : int;
  entity_counts : (string * int) list;
  edge_counts : (string * int) list;
  entrypoints : hub_info list;
  core_hubs : hub_info list;
  contracts_count : int;
  code_count : int;
  implemented_contracts : int;
  tests_count : int;
  failure_hotspots : (string * string list) list;
}

type search_hit = {
  entity_type : string;
  key : string;
  score : float;
  via : string;
  in_degree : int;
  out_degree : int;
  routes : string list;
  errors : string list;
  summary : string;
}

type edge_link = {
  direction : string;
  edge_kind : string;
  peer_type : string;
  peer_key : string;
  peer_summary : string;
}

type node_detail = {
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  title : string;
  text : string;
  lang : string;
  lines : int;
  exports : string list;
  symbol_lines : (string * int) list;
  routes : string list;
  errors : string list;
  deps : string list;
  test_cases : string list;
  source_excerpt : (int * string) list;
  outgoing : edge_link list;
  incoming : edge_link list;
  ref_observations : Reconstruct.ref_observation list;
  history_count : int;
}

type brief_probe = {
  topic : string;
  question : string;
  result : Semantic_ask.ask_result;
}

type brief_report = {
  map : map_report;
  probes : brief_probe list;
}

let sl xs = JArray (List.map (fun s -> JString s) xs)

let hub_to_json (h : hub_info) =
  JObject [ ("type", JString h.entity_type); ("key", JString h.key);
            ("in_degree", JInt (Int64.of_int h.in_degree)); ("out_degree", JInt (Int64.of_int h.out_degree));
            ("summary", JString h.summary) ]

let map_to_json (m : map_report) =
  JObject [
    ("repo", JString m.repo_name); ("committed_lsn", JInt m.committed_lsn);
    ("node_count", JInt (Int64.of_int m.node_count)); ("edge_count", JInt (Int64.of_int m.edge_count));
    ("entity_counts", JObject (List.map (fun (k, v) -> (k, JInt (Int64.of_int v))) m.entity_counts));
    ("edge_counts", JObject (List.map (fun (k, v) -> (k, JInt (Int64.of_int v))) m.edge_counts));
    ("contracts_count", JInt (Int64.of_int m.contracts_count)); ("code_count", JInt (Int64.of_int m.code_count));
    ("implemented_contracts", JInt (Int64.of_int m.implemented_contracts)); ("tests_count", JInt (Int64.of_int m.tests_count));
    ("entrypoints", JArray (List.map hub_to_json m.entrypoints));
    ("core_hubs", JArray (List.map hub_to_json m.core_hubs));
    ("failure_hotspots", JArray (List.map (fun (k, errs) -> JObject [ ("node", JString k); ("errors", sl errs) ]) m.failure_hotspots));
  ]

let search_to_json ~query (hits : search_hit list) =
  JObject [
    ("query", JString query); ("count", JInt (Int64.of_int (List.length hits)));
    ("hits", JArray (List.map (fun (h : search_hit) ->
      JObject [ ("type", JString h.entity_type); ("key", JString h.key); ("score", JFloat h.score);
                ("via", JString h.via); ("in_degree", JInt (Int64.of_int h.in_degree));
                ("out_degree", JInt (Int64.of_int h.out_degree)); ("routes", sl h.routes);
                ("errors", sl h.errors); ("summary", JString h.summary) ]) hits));
  ]

let link_to_json (l : edge_link) =
  JObject [ ("direction", JString l.direction); ("edge_kind", JString l.edge_kind);
            ("peer_type", JString l.peer_type); ("peer_key", JString l.peer_key); ("summary", JString l.peer_summary) ]

let detail_to_json (d : node_detail) =
  JObject [
    ("entity_type", JString d.entity_type); ("key", JString d.key);
    ("rev", JInt d.rev); ("lsn", JInt d.lsn); ("title", JString d.title); ("text", JString d.text);
    ("lang", JString d.lang); ("lines", JInt (Int64.of_int d.lines));
    ("exports", sl d.exports);
    ("symbol_lines", JArray (List.map (fun (k, ln) -> JObject [ ("symbol", JString k); ("line", JInt (Int64.of_int ln)) ]) d.symbol_lines));
    ("routes", sl d.routes); ("errors", sl d.errors);
    ("deps", sl d.deps); ("test_cases", sl d.test_cases);
    ("source_excerpt", JArray (List.map (fun (ln, txt) -> JObject [ ("line", JInt (Int64.of_int ln)); ("text", JString txt) ]) d.source_excerpt));
    ("outgoing", JArray (List.map link_to_json d.outgoing));
    ("incoming", JArray (List.map link_to_json d.incoming));
    ("history_count", JInt (Int64.of_int d.history_count));
  ]

let walk_to_json (w : Graph_walk.expand_result) =
  let st, sk = match w.seed with Some s -> (s.entity_type, s.key) | None -> ("", "") in
  JObject [
    ("start_type", JString st); ("start_key", JString sk);
    ("direction", JString (Graph_walk.direction_to_string w.direction));
    ("max_depth", JInt (Int64.of_int w.max_depth)); ("truncated", JBool w.truncated);
    ("nodes", JArray (List.map (fun (n : Graph_walk.node_summary) ->
      JObject [ ("type", JString n.entity_type); ("key", JString n.key); ("rev", JInt n.rev);
                ("in_degree", JInt (Int64.of_int n.in_degree)); ("out_degree", JInt (Int64.of_int n.out_degree)) ]) w.nodes));
    ("edges", JArray (List.map (fun (e : Reconstruct.graph_edge) ->
      JObject [ ("src", JString (e.src_type ^ ":" ^ e.src_key)); ("edge_kind", JString e.edge_kind);
                ("dst", JString (e.dst_type ^ ":" ^ e.dst_key)) ]) w.edges));
  ]

let brief_to_json (b : brief_report) =
  JObject [
    ("map", map_to_json b.map);
    ("probes", JArray (List.map (fun (p : brief_probe) ->
      JObject [ ("topic", JString p.topic); ("question", JString p.question); ("result", Semantic_ask.to_json p.result) ]) b.probes));
  ]
