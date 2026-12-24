(* Castagnoli CRC32C and cryptographic BLAKE2B-256 digests using OCaml 5 stdlib. *)

val crc32c_init : int
val crc32c_update : int -> string -> int -> int -> int
val crc32c_final : int -> int32
val crc32c : string -> int32
val crc32c_sub : string -> int -> int -> int32
val chain : prev_crc:int32 -> header_crc:int32 -> payload_crc:int32 -> int32
val blake2b_256_hex : string list -> string
