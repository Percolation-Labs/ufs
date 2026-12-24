(** UF-compatible grants authorization middleware for Recollect HTTP servers.

    Applies UF's monotonic authorization intersection
    ([surface ∩ signed scopes]) to every HTTP route while keeping Kubernetes
    probes ([/health], [/ready]) open and failing closed ([401]/[403]) on
    missing, malformed, expired, or insufficient credentials. *)

type exposure = Public | Http | Internal
type surface = All | Data | Admin

type actor = Grant_jwt.actor = {
  subject : string;
  scopes : string list;
  expires : int64;
}

type verifier = string -> (actor, string) result

type mode =
  | Off
  | Hs256 of { secret : string; issuer : string; audience : string; scope_claim : string }
  | Custom of verifier

type config = {
  mode : mode;
  stream_grant : string option;
      (** Optional monotonic stream grant (e.g. ["recollect:stream:uf.events"])
          required in addition to action grants on all data-plane routes. *)
  bind_author : bool;
      (** When [true], write endpoints enforce that each event's [author]
          matches the authenticated JWT [sub] (unless granted
          ["recollect:impersonate"]). *)
}

val off : config
val valid_grant : string -> bool

val hs256_config :
  secret:string ->
  ?issuer:string ->
  ?audience:string ->
  ?scope_claim:string ->
  ?stream_grant:string ->
  ?bind_author:bool ->
  unit ->
  (config, string) result

val oidc_jwks_config :
  jwks_source:Grant_jwks.source ->
  ?revocation_source:Grant_jwks.source ->
  ?refresh_s:float ->
  ?issuer:string ->
  ?audience:string ->
  ?scope_claim:string ->
  ?stream_grant:string ->
  ?bind_author:bool ->
  unit ->
  (config, string) result

val is_admin_path : string -> bool
val required_grants : ?stream_grant:string -> meth:string -> path:string -> unit -> (exposure * string list) option
val authorize : config -> surface:surface -> Http_types.request -> (actor option, Http_types.response) result
