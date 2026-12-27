(* Repository knowledge-graph ingestor for UFS.
   Builds a typed bitemporal graph of contracts, code modules, tests, docs,
   proposals, root overview, git history, and optional BotBoard history. *)

type summary = {
  repo_name : string;
  contracts : int;
  code_files : int;
  tests : int;
  doc_chunks : int;
  proposals : int;
  edges : int;
  git_commits : int;
  bb_records : int;
  total_appended : int;
}

val ingest_repo :
  ?include_bb:bool ->
  ?bb_branch:string ->
  ?git_commits:int ->
  ?max_records:int ->
  Disk_store.t ->
  repo:string ->
  (summary, string) result
