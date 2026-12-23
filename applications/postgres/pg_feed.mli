(** Continuous [/v1/replay] PostgreSQL feed provider with atomic cursor.

    Pure OCaml SQL generator over UFS [/v1/replay] JSON responses: emits one
    transactional ([BEGIN; ... COMMIT;]) PostgreSQL script per delta batch or
    full rebuild, advancing [recollect_feed_cursor] inside the same transaction
    as row mutations. *)

open Recollect

type cursor = {
  lineage : string;
  stream : string;
  last_lsn : int64;
  applied_frames : int64;
}

type batch_sql = {
  from_lsn : int64;
  to_lsn : int64;
  frame_count : int;
  sql : string;
  next_cursor : cursor;
}

val empty_cursor : ?lineage:string -> ?stream:string -> unit -> cursor
(** Initial cursor at LSN [0]. Empty [lineage] or [stream] adopts the first
    frame's lineage/stream on initial sync from LSN [0]. *)

val parse_replay_json : string -> (Frame.t list * int64, string) result
(** Parse a UFS [GET /v1/replay?after_lsn=N&limit=M] JSON body into
    [(frames, committed_lsn)]. Fails closed if the top-level [lineage] conflicts
    with any frame's [lineage]. *)

val generate_delta_sql :
  ?schema:string ->
  cursor:cursor ->
  frames:Frame.t list ->
  unit ->
  (batch_sql, string) result
(** Validate lineage/stream continuity and strictly monotonic
    [lsn > cursor.last_lsn], then emit one atomic [BEGIN; ... COMMIT;]
    PostgreSQL transaction into [schema] (default ["recollect"]) containing
    idempotent DDL, row mutations ([Live], [Tombstone], [Retract]), immutable
    [<schema>.feed_log] entries, and [<schema>.feed_cursor] advancement. *)

val generate_rebuild_sql :
  ?schema:string ->
  stream:string ->
  frames:Frame.t list ->
  unit ->
  (batch_sql, string) result
(** Emit one atomic [BEGIN; ... COMMIT;] PostgreSQL transaction that resets all
    projected rows, audit rows, and cursor for [(lineage, stream)] in [schema]
    (default ["recollect"]) and replays [frames] from LSN [0]. *)

val save_feed_cursor : path:string -> cursor -> (unit, string) result
(** Atomically persist [cursor] as JSON (tmp + [Unix.fsync] + [Unix.rename] +
    directory fsync). *)

val load_feed_cursor : path:string -> cursor option
(** Load a persisted feed cursor JSON file, or [None] if absent or malformed. *)

val write_sql_dir_sink : dir:string -> batch_sql -> (string, string) result
(** Atomically write [batch.sql] to [<dir>/batch-<from_lsn>-<to_lsn>.sql].
    Returns [Ok ""] without writing when [batch.frame_count = 0] and
    [batch.sql = ""]. *)

val apply_delta :
  ?schema:string ->
  cursor:cursor ->
  frames:Frame.t list ->
  apply_sql:(string -> (unit, string) result) ->
  unit ->
  (batch_sql, string) result
(** Generate a delta batch and invoke [apply_sql batch.sql] when non-empty.
    Returns [Ok batch] only if [apply_sql] succeeds. *)

val apply_rebuild :
  ?schema:string ->
  stream:string ->
  frames:Frame.t list ->
  apply_sql:(string -> (unit, string) result) ->
  unit ->
  (batch_sql, string) result
(** Generate a rebuild-from-0 batch and invoke [apply_sql batch.sql].
    Returns [Ok batch] only if [apply_sql] succeeds. *)
