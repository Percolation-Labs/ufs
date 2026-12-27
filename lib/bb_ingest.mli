(** Pure-OCaml BotBoard ([refs/heads/botboard]) history ingestor for UFS.
    Reads [state.json] from a repository's [botboard] git branch and writes
    typed [bb_module], [bb_agent], [bb_card], [bb_evidence], and [bb_message]
    records with explicit graph [refs] ([touches], [verifies], [authored_by],
    [mentions]) into a Recollect {!Disk_store.t}. *)

type summary = {
  modules : int;
  agents : int;
  cards : int;
  evidence : int;
  messages : int;
  total : int;
}

val ingest_repo :
  ?branch:string ->
  Disk_store.t ->
  repo:string ->
  (summary, string) result
