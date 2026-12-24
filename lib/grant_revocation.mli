(** Live grant revocation (cached policy list & optional introspection hook) and
    strict author-to-subject provenance binding for Recollect writes.

    Fails closed when revocation state cannot be loaded or expires past its
    configured grace window. *)

type policy = {
  revoked_subjects : string list;
  revoked_jtis : string list;
  not_before_by_subject : (string * int64) list;
}

type t

val parse_policy : string -> (policy, string) result
(** Parses a JSON revocation policy document:
    [{"revoked_subjects": [...], "revoked_jtis": [...],
      "not_before_by_subject": {"alice": 1700000000}}]. *)

val create : ?refresh_s:float -> ?grace_s:float -> Grant_jwks.source -> t
(** Creates a thread-safe cached revocation checker backed by a
    {!Grant_jwks.source}. Fails closed if never loaded or stale past
    [refresh_s +. grace_s]. *)

val create_with_hook :
  ?ttl_s:float ->
  (Grant_jwt.actor -> jti:string option -> (unit, string) result) ->
  t
(** Creates a fail-closed revocation checker backed by an introspection hook
    with a bounded cache TTL (default 10s). *)

val check :
  ?now:int64 ->
  t ->
  Grant_jwt.actor ->
  jti:string option ->
  (unit, string) result
(** Checks whether [actor] / [jti] is permitted by [t]. *)

val wrap_verifier :
  ?revocation:t ->
  (string -> (Grant_jwt.actor * string option, string) result) ->
  (string -> (Grant_jwt.actor, string) result)
(** Wraps a token verifier returning [(actor, jti_opt)] with optional live
    revocation enforcement. *)

val check_author_binding :
  actor:Grant_jwt.actor -> author:string -> (unit, string) result
(** Enforces UFS provenance binding: [author] must equal [actor.subject] unless
    [actor.scopes] contains ["recollect:impersonate"]. *)
