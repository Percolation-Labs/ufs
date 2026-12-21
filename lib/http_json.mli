(** Compact JSON value, emitter and strict recursive-descent parser. *)

type json =
  | JNull
  | JBool of bool
  | JInt of int64
  | JFloat of float
  | JString of string
  | JArray of json list
  | JObject of (string * json) list

val json_to_string : json -> string
(** Compact encoding; non-finite floats encode as [null]. *)

module Json_parser : sig
  val parse : string -> (json, string) result
  (** Parses one complete JSON document; trailing characters are an error. *)
end
