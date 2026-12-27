(* Types and JSON encoders for Repo_explore. *)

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

val map_to_json : map_report -> Http_json.json
val search_to_json : query:string -> search_hit list -> Http_json.json
val detail_to_json : node_detail -> Http_json.json
val walk_to_json : Graph_walk.expand_result -> Http_json.json
val brief_to_json : brief_report -> Http_json.json
