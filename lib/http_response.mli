(** URL decoding, query-parameter readers and JSON response builders. *)

val url_decode : plus_as_space:bool -> string -> string
val parse_query : string -> (string * string) list

val json_response :
  ?status:int -> ?reason:string -> Http_json.json -> Http_types.response
(** Defaults to [200 OK]. *)

val bad_request : string -> Http_types.response
val method_not_allowed : unit -> Http_types.response
val not_found : unit -> Http_types.response

val query_nonempty : (string * string) list -> string -> string option
val query_int64_opt :
  (string * string) list -> string -> (int64 option, string) result
val query_int_opt :
  (string * string) list -> string -> (int option, string) result
(** Absent or empty parameters are [Ok None]; [query_int_opt] rejects
    negative values. *)
