(** Shared pure-OCaml RSA-SHA256 (RFC 8017 RSASSA-PKCS1-v1_5), Montgomery
    modular exponentiation, PEM decoding, and strict ASN.1 DER TLV parsing.

    Shared by OIDC/JWKS ([Grant_jwks]) and Raft peer X.509 mTLS ([Raft_x509])
    with zero external opam dependencies. *)

type der_node = {
  tag : int;
  raw_start : int;
  raw_len : int;
  value : string;
}

val mod_pow : base:string -> exp:string -> modulus:string -> (string, string) result
(** Big-endian unsigned modular exponentiation [base^exp mod modulus] for odd
    [modulus >= 3], returning a big-endian byte string of length [String.length modulus]. *)

val verify_rs256 : n:string -> e:string -> msg:string -> signature:string -> bool
(** Verifies an RFC 8017 RSASSA-PKCS1-v1_5 SHA-256 signature. *)

val sign_rs256 : n:string -> d:string -> msg:string -> (string, string) result
(** Produces an RFC 8017 RSASSA-PKCS1-v1_5 SHA-256 signature. *)

val decode_pem : label:string -> string -> (string, string) result
(** Extracts and base64-decodes a PEM block with [-----BEGIN <label>-----]. *)

val parse_der_at : string -> int -> (der_node * int, string) result
(** Parses one ASN.1 DER TLV element starting at offset [pos], returning
    [(node, next_pos)]. Rejects indefinite and non-canonical lengths. *)

val parse_der_children : string -> (der_node list, string) result
(** Parses all concatenated DER TLV children inside a constructed value. *)

val der_uint_bytes : der_node -> (string, string) result
(** Extracts positive big-endian unsigned integer bytes from a DER INTEGER (0x02). *)
