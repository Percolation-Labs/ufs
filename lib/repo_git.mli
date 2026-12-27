(* Bitemporal git commit history ingestor for UFS repository graphs.
   Appends `commit` nodes with real author timestamps as `valid_from_ms` and
   `modified` edges linking directly to live code, contract, test, and doc nodes. *)

val ingest_git_history :
  ?limit:int ->
  Disk_store.t ->
  repo:string ->
  (int, string) result
