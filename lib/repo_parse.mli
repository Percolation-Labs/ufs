(* Multi-language pure-OCaml static source analyzer for repository graph ingestion. *)

type file_summary = {
  lang : string;
  module_name : string;
  line_count : int;
  purpose : string;
  exports : string list;
  export_lines : (string * int) list;
  routes : string list;
  errors : string list;
  deps : string list;
  test_cases : string list;
}

val contains_sub : sub:string -> string -> bool
val is_code_ext : string -> bool
val is_contract_path : string -> bool
val is_test_path : string -> bool
val is_entrypoint_path : string -> bool
val lang_of_ext : string -> string
val module_name_of_path : string -> string

val analyze : path:string -> content:string -> file_summary
val format_concise_text :
  ?contract_purpose:string ->
  ?is_example:bool ->
  rel_path:string ->
  is_contract:bool ->
  is_test:bool ->
  file_summary ->
  string
