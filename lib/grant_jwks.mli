(** Production OIDC/JWKS ([RS256]) JWT verification and thread-safe JWKS cache.

    Pure OCaml 5 stdlib ([unix], [threads]) built on {!Crypto_rsa} and
    {!Grant_jwt} with zero external opam dependencies. *)

type jwk = {
  kid : string option;
  n : string;
  e : string;
}

type source =
  | Static of string
  | File of string
  | Http_url of string

type cache

val source_of_string : string -> source
(** Parses [http://...], [https://...], [file://...], or a raw filesystem path. *)

val fetch_source : ?timeout_s:float -> source -> (string, string) result
(** Fetches raw UTF-8/JSON text from a {!source} with bounded size and timeout. *)

val parse_jwks : string -> (jwk list, string) result
(** Parses a JWKS document ([{"keys": [...]}]) filtering valid RSA signing keys
    ([kty = "RSA"], decoded modulus [n >= 128] bytes and odd, [e > 0], optional
    [use = "sig"], optional [alg = "RS256"]). *)

val create_cache : ?refresh_s:float -> ?min_refetch_s:float -> source -> cache
(** Creates a thread-safe fail-closed JWKS cache with TTL refresh and
    rate-limited on-demand refresh on unknown [kid] for zero-downtime key
    rollover. *)

val verify_rs256_token :
  ?now:int64 ->
  ?scope_claim:string ->
  issuer:string ->
  audience:string ->
  jwks:jwk list ->
  string ->
  (Grant_jwt.actor * string option, string) result
(** Verifies an [RS256] JWT against [jwks], enforcing strict header/claim
    checks and returning [(actor, jti_opt)]. *)

val make_verifier :
  ?scope_claim:string ->
  ?now_fn:(unit -> int64) ->
  issuer:string ->
  audience:string ->
  cache ->
  (string -> (Grant_jwt.actor * string option, string) result)
(** Builds a fail-closed RS256 token verifier backed by a live JWKS {!cache}. *)

val sign_rs256_for_test :
  kid:string option ->
  n:string ->
  d:string ->
  issuer:string ->
  audience:string ->
  subject:string ->
  scopes:string list ->
  ?jti:string ->
  ttl_s:int ->
  ?now:int64 ->
  unit ->
  (string, string) result
(** Signs an RS256 JWT for tests and local tooling. *)

val extract_rsa_key_from_pem : string -> (string * string * string, string) result
(** Extracts [(n, e, d)] unsigned big-endian bytes from a PKCS#1
    ([RSA PRIVATE KEY]) or PKCS#8 ([PRIVATE KEY]) PEM document. *)
