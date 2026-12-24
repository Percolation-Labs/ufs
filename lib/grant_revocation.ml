(* Live grant revocation (cached policy list or fail-closed introspection hook)
   and strict author-to-subject provenance binding. *)

open Http_json

type policy = {
  revoked_subjects : string list;
  revoked_jtis : string list;
  not_before_by_subject : (string * int64) list;
}

type list_state = {
  source : Grant_jwks.source;
  refresh_s : float;
  grace_s : float;
  mu : Mutex.t;
  mutable policy : policy option;
  mutable last_loaded : float;
}

type hook_state = {
  ttl_s : float;
  fn : Grant_jwt.actor -> jti:string option -> (unit, string) result;
  mu : Mutex.t;
  cache : (string, (unit, string) result * float) Hashtbl.t;
}

type t = List_source of list_state | Hook of hook_state

let parse_string_list field = function
  | None -> Ok []
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | JString s :: rest when String.trim s <> "" -> loop (s :: acc) rest
        | _ -> Error (field ^ " must contain non-empty strings")
      in
      loop [] xs
  | Some _ -> Error (field ^ " must be a JSON array")

let parse_not_before = function
  | None -> Ok []
  | Some (JObject kvs) when Grant_jwt.has_unique_keys kvs ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | (sub, v) :: rest -> (
            match Grant_jwt.extract_int64 v with
            | Some ts when String.trim sub <> "" -> loop ((sub, ts) :: acc) rest
            | _ -> Error "not_before_by_subject entries must map non-empty subject to integer epoch")
      in
      loop [] kvs
  | Some _ -> Error "not_before_by_subject must be a JSON object with unique keys"

let parse_policy raw =
  match Json_parser.parse raw with
  | Ok (JObject fields) when Grant_jwt.has_unique_keys fields -> (
      match
        ( parse_string_list "revoked_subjects" (List.assoc_opt "revoked_subjects" fields),
          parse_string_list "revoked_jtis" (List.assoc_opt "revoked_jtis" fields),
          parse_not_before (List.assoc_opt "not_before_by_subject" fields) )
      with
      | Ok revoked_subjects, Ok revoked_jtis, Ok not_before_by_subject ->
          Ok { revoked_subjects; revoked_jtis; not_before_by_subject }
      | Error e, _, _ | Ok _, Error e, _ | Ok _, Ok _, Error e -> Error e)
  | _ -> Error "revocation policy must be a JSON object with unique keys"

let create ?(refresh_s = 15.0) ?(grace_s = 30.0) source =
  List_source
    {
      source;
      refresh_s = max 0.0 refresh_s;
      grace_s = max 0.0 grace_s;
      mu = Mutex.create ();
      policy = None;
      last_loaded = 0.0;
    }

let create_with_hook ?(ttl_s = 10.0) fn =
  Hook { ttl_s = max 0.0 ttl_s; fn; mu = Mutex.create (); cache = Hashtbl.create 64 }

let load_policy (st : list_state) =
  let now = Unix.gettimeofday () in
  let cached =
    Mutex.protect st.mu (fun () ->
      match st.policy with
      | Some p when now -. st.last_loaded < st.refresh_s -> Some p
      | _ -> None)
  in
  match cached with
  | Some p -> Ok p
  | None ->
      let fetched =
        match Grant_jwks.fetch_source st.source with
        | Error _ as e -> e
        | Ok body -> parse_policy body
      in
      let ts = Unix.gettimeofday () in
      Mutex.protect st.mu (fun () ->
        match fetched with
        | Ok p ->
            st.policy <- Some p;
            st.last_loaded <- ts;
            Ok p
        | Error err -> (
            match st.policy with
            | Some p when ts -. st.last_loaded < st.refresh_s +. st.grace_s -> Ok p
            | _ -> Error ("revocation list unavailable: " ^ err)))

let check_policy ~now ~iat_opt pol (actor : Grant_jwt.actor) ~jti =
  if List.mem actor.subject pol.revoked_subjects then
    Error ("subject revoked: " ^ actor.subject)
  else
    match jti with
    | Some j when List.mem j pol.revoked_jtis -> Error ("token jti revoked: " ^ j)
    | _ -> (
        match List.assoc_opt actor.subject pol.not_before_by_subject with
        | None -> Ok ()
        | Some cutoff -> (
            match iat_opt with
            | Some iat ->
                if iat < cutoff || actor.expires <= cutoff then
                  Error ("token issued before subject revocation cutoff: " ^ actor.subject)
                else Ok ()
            | None ->
                if now < cutoff || actor.expires <= cutoff then
                  Error ("subject rejected by not_before cutoff: " ^ actor.subject)
                else Ok ()))

let max_hook_cache = 4096

let check_hook (st : hook_state) (actor : Grant_jwt.actor) ~jti =
  let now = Unix.gettimeofday () in
  let key = actor.subject ^ "\x00" ^ Option.value jti ~default:"" in
  let cached =
    Mutex.protect st.mu (fun () ->
      match Hashtbl.find_opt st.cache key with
      | Some (res, ts) when now -. ts < st.ttl_s -> Some res
      | _ -> None)
  in
  match cached with
  | Some res -> res
  | None ->
      let res =
        try st.fn actor ~jti
        with exn -> Error ("revocation hook failed: " ^ Printexc.to_string exn)
      in
      let ts = Unix.gettimeofday () in
      Mutex.protect st.mu (fun () ->
        if Hashtbl.length st.cache >= max_hook_cache then Hashtbl.clear st.cache;
        Hashtbl.replace st.cache key (res, ts));
      res

let check_internal ?(now = Int64.of_float (Unix.time ())) ~iat_opt rev actor ~jti =
  match rev with
  | List_source st -> (
      match load_policy st with
      | Error _ as e -> e
      | Ok pol -> check_policy ~now ~iat_opt pol actor ~jti)
  | Hook st -> check_hook st actor ~jti

let check ?now rev actor ~jti = check_internal ?now ~iat_opt:None rev actor ~jti

let extract_token_iat token =
  match String.split_on_char '.' token with
  | [ _; p_b64; _ ] -> (
      match Grant_jwt.base64url_decode p_b64 with
      | Ok p_raw -> (
          match Json_parser.parse p_raw with
          | Ok (JObject pf) -> (
              match Option.bind (List.assoc_opt "iat" pf) Grant_jwt.extract_int64 with
              | Some _ as v -> v
              | None -> Option.bind (List.assoc_opt "nbf" pf) Grant_jwt.extract_int64)
          | _ -> None)
      | Error _ -> None)
  | _ -> None

let wrap_verifier ?revocation base_verifier token =
  match base_verifier token with
  | Error _ as e -> e
  | Ok (actor, jti) -> (
      match revocation with
      | None -> Ok actor
      | Some rev -> (
          let iat_opt = extract_token_iat token in
          match check_internal ~iat_opt rev actor ~jti with
          | Ok () -> Ok actor
          | Error _ as e -> e))

let check_author_binding ~(actor : Grant_jwt.actor) ~author =
  if String.trim author = "" then Error "author must not be empty"
  else if String.trim actor.subject = "" then Error "actor subject must not be empty"
  else if author = actor.subject then Ok ()
  else if List.mem "recollect:impersonate" actor.scopes then Ok ()
  else
    Error
      (Printf.sprintf "provenance mismatch: author %S does not match authenticated subject %S"
         author actor.subject)
