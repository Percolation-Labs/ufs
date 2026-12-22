(** In-memory secondary field index over committed Recollect frames.

    Indexes top-level JSON object fields (string, integer, and boolean values)
    as well as simple semicolon-delimited [k=v;k2=v2] payloads for configured
    fields, plus built-in [entity_type] and [kind] lookups.

    Tracks the currently indexed field values per [(stream, entity_type, key)]
    so that live updates cleanly remove stale values and tombstones/retractions
    never leave ghost matches. *)

type t

val default_fields : string list
(** Default indexed payload fields:
    [["status"; "verdict"; "op"; "owner"; "priority"]]. *)

val create : ?fields:string list -> unit -> t
(** Create an empty secondary index for [fields] (defaults to
    {!default_fields}). *)

val index_frame : t -> Frame.t -> unit
(** Incrementally update the index with a committed frame.

    - [Frame.Live]: removes any previously indexed values for
      [(stream, entity_type, key)], parses top-level JSON object or [k=v;k2=v2]
      payload fields, and indexes the latest values.
    - [Frame.Tombstone] / [Frame.Omitted _]: removes all indexed entries for
      [(stream, entity_type, key)].
    - [Frame.Retract target_lsn]: removes the retracted target if it is the
      currently indexed live revision for its key. *)

val rebuild : ?fields:string list -> Frame.t list -> t
(** Build a fresh secondary index by replaying committed frames in order. *)

val query :
  ?entity_type:string ->
  field:string ->
  value:string ->
  ?limit:int ->
  t ->
  Frame.t list
(** Return matching live latest frames where [field = value], optionally
    filtered by [entity_type], sorted ascending by [(entity_type, key)] and
    capped at [limit] (default [100]). *)

val indexed_fields : t -> string list
(** Return the configured list of indexed payload fields. *)

val stats : t -> (string * int) list
(** Return [(field, indexed_key_count)] for each configured indexed field. *)

val extract_payload_fields : string -> (string * string) list
(** Parse top-level JSON object scalars or semicolon-delimited [k=v] pairs from
    a frame payload. *)
