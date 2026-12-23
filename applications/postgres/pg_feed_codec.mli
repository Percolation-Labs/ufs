(** Replay JSON decoding, SQL literal escaping, and atomic file persistence
    for [Pg_feed]. *)

open Recollect

val sql_str : string -> string
val sql_opt_i64 : int64 option -> string
val schema_ident : string -> string
val qualified_table : schema:string -> string -> string
val entity_table : schema:string -> string -> string
val refs_to_json : Frame.ref_edge list -> string

val req_str : (string * Http_json.json) list -> string -> (string, string) result
val req_i64 : (string * Http_json.json) list -> string -> (int64, string) result

val parse_replay_json : string -> (Frame.t list * int64, string) result
val atomic_write : path:string -> string -> (unit, string) result
