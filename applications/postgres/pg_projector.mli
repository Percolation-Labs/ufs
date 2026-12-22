(** Reviewable PostgreSQL projector DDL/DML generator, durable cursor
    persistence, and canonical BLAKE2B-256 convergence verification.

    Generates SQL scripts for explicit review and transactional application;
    never executes DDL or writes against a database blindly. *)

open Recollect

val generate_ddl : stream:string -> entity_types:string list -> string
(** Emit clean, reviewable, idempotent PostgreSQL DDL containing:
    - [recollect_checkpoints] table for projector cursor & hash tracking
    - [recollect_entities] canonical entity table keyed by
      [(lineage, stream, entity_type, entity_key)]
    - One normalized [recollect_entity_<type>] table per unique entity type in
      [entity_types] with the same primary key and temporal/revision columns. *)

val generate_upsert_sql : Reconstruct.snapshot -> string
(** Emit one transactional ([BEGIN; ... COMMIT;]) PostgreSQL script containing
    idempotent [INSERT ... ON CONFLICT DO UPDATE] statements for every row in
    [snapshot] plus checkpoint advancement into [recollect_checkpoints]. *)

val canonical_rows_hash :
  lineage:string ->
  projector_version:string ->
  Reconstruct.rel_row list ->
  string
(** Order-independent canonical BLAKE2B-256 hash of a relational row set. *)

val verify_convergence :
  source:Reconstruct.snapshot ->
  projected_rows:Reconstruct.rel_row list ->
  (string, string) result
(** Compute the canonical BLAKE2B-256 row-set hash on both [source.rows] and
    [projected_rows] and verify exact parity. Returns [Ok hash] on match or
    [Error explanation] on any divergence. *)

val save_cursor :
  path:string ->
  lineage:string ->
  stream:string ->
  lsn:int64 ->
  hash:string ->
  (unit, string) result
(** Atomically persist a JSON cursor checkpoint (tmp + [Unix.fsync] +
    [Unix.rename] + directory fsync) recording [(lineage, stream, lsn, hash)]. *)

val load_cursor : path:string -> (string * string * int64 * string) option
(** Load [(lineage, stream, lsn, hash)] from a persisted cursor JSON file, or
    [None] if absent or malformed. *)
