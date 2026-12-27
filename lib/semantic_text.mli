(** Pure-OCaml UTF-8 hygiene, markdown/HTML prose cleaning, and fence-aware
    overlapping document chunking for UFS semantic indexing. *)

val normalize_ws : string -> string
val sanitize_utf8 : string -> string
val utf8_trunc : int -> string -> string
val clean_prose : string -> string
val split_markdown_chunks : base_key:string -> max_c:int -> overlap:int -> string -> (string * string * string) list
