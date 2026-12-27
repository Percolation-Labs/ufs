(* Coding-agent repository explorer over Recollect's CSR Walk_index and Semantic_ask. *)

include module type of Repo_explore_types

val resolve_key : Walk_index.t -> string -> (string * string, string) result
val repo_map : Disk_store.t -> map_report
val search_repo : ?entity_type:string -> ?limit:int -> Disk_store.t -> query:string -> search_hit list
val inspect_node :
  ?source_range:int * int ->
  ?symbol:string ->
  Disk_store.t ->
  query:string ->
  (node_detail, string) result
val walk_node :
  ?depth:int ->
  ?direction:Graph_walk.direction ->
  ?edge_kinds:string list ->
  ?limit:int ->
  Disk_store.t ->
  query:string ->
  (Graph_walk.expand_result, string) result
val repo_brief : ?url:string -> ?hops:int -> Disk_store.t -> (brief_report, string) result
