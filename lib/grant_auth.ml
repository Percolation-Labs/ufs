(* UF-compatible grants authorization middleware for Recollect HTTP servers. *)

open Http_types
open Http_json
open Http_response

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
  bind_author : bool;
}

let off = { mode = Off; stream_grant = None; bind_author = false }

let valid_grant s =
  s <> "" && String.for_all (fun c -> c >= '!' && c <= '~' && c <> '"' && c <> '\\') s

let check_stream_grant = function
  | Some g when not (valid_grant g) -> Error ("invalid stream grant: " ^ g)
  | _ -> Ok ()

let hs256_config ~secret ?(issuer = "uf-local") ?(audience = "recollect")
    ?(scope_claim = "scope") ?stream_grant ?(bind_author = false) () =
  if String.length secret < 32 then Error "HS256 auth requires secret >= 32 bytes"
  else
    match check_stream_grant stream_grant with
    | Error e -> Error e
    | Ok () -> Ok { mode = Hs256 { secret; issuer; audience; scope_claim }; stream_grant; bind_author }

let oidc_jwks_config ~jwks_source ?revocation_source ?(refresh_s = 300.0)
    ?(issuer = "uf-local") ?(audience = "recollect") ?(scope_claim = "scope")
    ?stream_grant ?(bind_author = false) () =
  match check_stream_grant stream_grant with
  | Error e -> Error e
  | Ok () ->
      let cache = Grant_jwks.create_cache ~refresh_s jwks_source in
      let revocation = Option.map (Grant_revocation.create ~refresh_s:(min refresh_s 15.0)) revocation_source in
      let base = Grant_jwks.make_verifier ~scope_claim ~issuer ~audience cache in
      let verifier = Grant_revocation.wrap_verifier ?revocation base in
      Ok { mode = Custom verifier; stream_grant; bind_author }

let is_admin_path path =
  String.starts_with ~prefix:"/v1/raft/" path
  || String.starts_with ~prefix:"/v1/otel/" path
  || path = "/v1/verify"

let with_stream_grant stream_grant grants =
  match stream_grant with
  | Some g when g <> "" -> List.sort_uniq String.compare (g :: grants)
  | _ -> grants

let required_grants ?stream_grant ~meth ~path () =
  match (meth, path) with
  | "GET", ("/" | "/health" | "/ready") -> Some (Public, [])
  | "POST", ("/v1/append" | "/v1/append-batch" | "/v1/vectors") ->
      Some (Http, with_stream_grant stream_grant [ "recollect:write" ])
  | "POST", "/v1/checkpoint" ->
      Some (Http, with_stream_grant stream_grant [ "recollect:checkpoint"; "recollect:write" ])
  | "GET", ("/v1/entity" | "/v1/keys" | "/v1/catalog" | "/v1/index" | "/v1/vectors" | "/v1/graph"
           | "/v1/checkpoints" | "/v1/history" | "/v1/reconstruct" | "/v1/replay")
  | "POST", ("/v1/index/search" | "/v1/graph/expand" | "/v1/semantic/join" | "/v1/semantic/expand") ->
      Some (Http, with_stream_grant stream_grant [ "recollect:read" ])
  | "GET", "/v1/verify" -> Some (Internal, [ "recollect:verify" ])
  | "GET", ("/v1/otel/metrics" | "/v1/otel/traces") -> Some (Internal, [ "recollect:otel:read" ])
  | "GET", "/v1/raft/status" -> Some (Internal, [ "recollect:admin:read" ])
  | "POST", ("/v1/raft/transfer-leader" | "/v1/raft/snapshot") ->
      Some (Internal, [ "recollect:admin:operate" ])
  | "POST", "/v1/raft/conf-change" -> Some (Internal, [ "recollect:admin:membership" ])
  | "POST", "/v1/raft/faults" -> Some (Internal, [ "recollect:admin:faults" ])
  | _ -> None

let unauthorized msg =
  json_response ~status:401 ~reason:"Unauthorized"
    (JObject [ ("error", JString msg) ])

let forbidden msg =
  json_response ~status:403 ~reason:"Forbidden"
    (JObject [ ("error", JString msg) ])

let extract_bearer headers =
  match
    List.find_map
      (fun (k, v) -> if String.lowercase_ascii (String.trim k) = "authorization" then Some (String.trim v) else None)
      headers
  with
  | None -> Error "missing Authorization bearer token"
  | Some v ->
      if String.length v > 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " then
        let tok = String.trim (String.sub v 7 (String.length v - 7)) in
        if tok = "" || String.contains tok ' ' then Error "malformed bearer token" else Ok tok
      else Error "Authorization header must use Bearer scheme"

let verify_token mode tok =
  match mode with
  | Off -> Ok { subject = "anonymous"; scopes = []; expires = Int64.max_int }
  | Hs256 { secret; issuer; audience; scope_claim } ->
      Grant_jwt.verify_hs256 ~secret ~issuer ~audience ~scope_claim tok
  | Custom fn -> fn tok

let surface_allows ~surface ~path =
  match surface with
  | All -> true
  | Data -> not (is_admin_path path)
  | Admin -> path = "/health" || path = "/ready" || is_admin_path path

let authorize cfg ~surface (req : request) =
  if not (surface_allows ~surface ~path:req.path) then Error (not_found ())
  else
    match cfg.mode with
    | Off -> Ok None
    | Hs256 _ | Custom _ -> (
        match required_grants ?stream_grant:cfg.stream_grant ~meth:req.meth ~path:req.path () with
        | Some (Public, []) -> Ok None
        | None -> (
            (* Unknown paths/methods still require a valid token so unauthenticated
               callers cannot probe internal endpoints. *)
            match extract_bearer req.headers with
            | Error msg -> Error (unauthorized msg)
            | Ok tok -> (
                match verify_token cfg.mode tok with
                | Error msg -> Error (unauthorized msg)
                | Ok actor -> Ok (Some actor)))
        | Some (_, needed) -> (
            match extract_bearer req.headers with
            | Error msg -> Error (unauthorized msg)
            | Ok tok -> (
                match verify_token cfg.mode tok with
                | Error msg -> Error (unauthorized msg)
                | Ok actor ->
                    let missing = List.filter (fun g -> not (List.mem g actor.scopes)) needed in
                    if missing = [] then Ok (Some actor)
                    else
                      Error
                        (forbidden
                           (Printf.sprintf "missing required grant(s): %s" (String.concat ", " missing))))))
