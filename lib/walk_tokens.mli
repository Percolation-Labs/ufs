(** Pure ASCII tokenization, posting compaction, and zero-AST JSON field
    extraction shared by {!Walk_text_index}. *)

val is_alpha : char -> bool
val is_alnum : char -> bool
val is_kw_char : char -> bool
val has_alpha : string -> bool
val longest_alpha_run : string -> string
val emit_alnum : buf:Buffer.t -> emit:(string -> unit) -> string -> int -> int -> unit
val emit_kw_toks : buf:Buffer.t -> emit:(string -> unit) -> string -> int -> int -> unit
val emit_alpha : buf:Buffer.t -> emit:(string -> unit) -> string -> int -> int -> unit
val emit_json_value_tokens : buf:Buffer.t -> emit:(string -> unit) -> string -> unit
val push_rev : ('a, int list) Hashtbl.t -> 'a -> int -> unit
val freeze_postings : ('a, int list) Hashtbl.t -> ('a, int array) Hashtbl.t
val extract_field_index : Reconstruct.rel_row array -> field:string -> (string, int array) Hashtbl.t
val row_sem_tokens : Reconstruct.rel_row -> string list
val bsearch_mem : int array -> int -> bool
val contains_sub : string -> string -> bool
val query_tokens : string -> string list
val row_matches_field : field:string -> value:string -> Reconstruct.rel_row -> bool
val row_matches_tokens : string list -> Reconstruct.rel_row -> bool
