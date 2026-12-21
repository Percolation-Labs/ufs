val encode : Frame.t -> string
(** Full raw frame JSON object. Strings map each byte to U+0000..U+00FF for
    valid JSON even for binary payloads; [record_hex] is authoritative canonical
    Frame.encode_record bytes. Consumers can reconstruct all original bytes. *)

val string : string -> string
(** JSON string with the same reversible byte mapping. *)
