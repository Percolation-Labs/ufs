(** Background periodic checkpoint saver and bounded pruner for [Disk_store]. *)

type t

val start :
  dir:string ->
  every_lsn:int64 ->
  ?keep:int ->
  ?poll_ms:int ->
  with_store:((Disk_store.t -> unit) -> unit) ->
  unit ->
  t
(** Start a background thread polling every [poll_ms] (default [200] ms) that
    saves a durable checkpoint via {!Checkpoint.save} and prunes older files
    via {!Checkpoint.prune} (default [keep = 3]) whenever
    [committed_lsn >= last_saved_lsn + every_lsn]. Returns an inert handle
    (no thread) when [every_lsn <= 0L]. *)

val stop : t -> unit
(** Stop and join the background checkpoint thread. Idempotent. *)

val saved_count : t -> int
(** Number of checkpoints successfully saved by this handle since {!start}. *)
