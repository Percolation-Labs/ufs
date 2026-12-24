(* Production OIDC/JWKS (RS256) JWT verification, PEM key extraction, and
   thread-safe JWKS cache using pure OCaml 5 stdlib (unix, threads). *)

open Http_json

type jwk = { kid : string option; n : string; e : string }
type source = Static of string | File of string | Http_url of string

type cache = {
  source : source; refresh_s : float; min_refetch_s : float; mu : Mutex.t;
  mutable keys : jwk list option; mutable last_loaded : float; mutable last_refetch_attempt : float;
}

let max_fetch_bytes = 1_048_576

let source_of_string raw =
  let s = String.trim raw in
  if String.starts_with ~prefix:"http://" s || String.starts_with ~prefix:"https://" s then Http_url s
  else if String.starts_with ~prefix:"file://" s then File (String.sub s 7 (String.length s - 7))
  else File s

let strip_zeros s =
  let n = String.length s and i = ref 0 in
  while !i < n && Char.code s.[!i] = 0 do incr i done;
  if !i = n then "" else String.sub s !i (n - !i)

let parse_http_url raw =
  let s = String.trim raw in
  if not (String.starts_with ~prefix:"http://" s) then Error "expected http:// URL"
  else
    let rest = String.sub s 7 (String.length s - 7) in
    let hp, path = match String.index_opt rest '/' with None -> (rest, "/") | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i)) in
    match String.rindex_opt hp ':' with
    | None -> if hp = "" then Error "empty HTTP host" else Ok (hp, 80, path)
    | Some col ->
        let host = String.sub hp 0 col and ps = String.sub hp (col + 1) (String.length hp - col - 1) in
        match int_of_string_opt ps with Some p when host <> "" && p > 0 && p <= 65535 -> Ok (host, p, path) | _ -> Error ("invalid HTTP URL: " ^ raw)

let read_fd_bounded fd =
  let buf = Buffer.create 1024 and tmp = Bytes.create 4096 and total = ref 0 in
  let rec loop () =
    match Unix.read fd tmp 0 (Bytes.length tmp) with
    | 0 -> Ok (Buffer.contents buf)
    | n ->
        total := !total + n;
        if !total > max_fetch_bytes then Error "HTTP response exceeds 1 MiB limit"
        else (Buffer.add_subbytes buf tmp 0 n; loop ())
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()

let find_sub ~sub s pos =
  let n = String.length s and m = String.length sub in
  let rec go i = if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1) in
  go pos

let decode_chunked body =
  let n = String.length body and out = Buffer.create (String.length body) in
  let rec loop pos =
    match find_sub ~sub:"\r\n" body pos with
    | None -> Error "truncated chunked HTTP body"
    | Some cr ->
        let sz_s = String.trim (String.sub body pos (cr - pos)) in
        let hex = match String.index_opt sz_s ';' with Some i -> String.sub sz_s 0 i | None -> sz_s in
        match int_of_string_opt ("0x" ^ hex) with
        | Some 0 -> Ok (Buffer.contents out)
        | Some sz when sz > 0 && cr + 2 + sz + 2 <= n -> Buffer.add_substring out body (cr + 2) sz; loop (cr + 2 + sz + 2)
        | _ -> Error "invalid chunked HTTP payload"
  in
  loop 0

let fetch_http_plain ~timeout_s url =
  match parse_http_url url with
  | Error _ as e -> e
  | Ok (host, port, path) -> (
      try
        match Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
        | [] -> Error ("cannot resolve host: " ^ host)
        | ai :: _ ->
            let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
            Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
              Unix.setsockopt fd Unix.TCP_NODELAY true;
              Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout_s;
              Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout_s;
              Unix.connect fd ai.ai_addr;
              let req = Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s:%d\r\nAccept: application/json\r\nConnection: close\r\n\r\n" path host port in
              let rec send off =
                if off < String.length req then
                  match Unix.write_substring fd req off (String.length req - off) with
                  | k -> send (off + k) | exception Unix.Unix_error (Unix.EINTR, _, _) -> send off
              in
              send 0;
              match read_fd_bounded fd with
              | Error _ as e -> e
              | Ok raw -> (
                  match find_sub ~sub:"\r\n\r\n" raw 0 with
                  | None -> Error "malformed HTTP response"
                  | Some sep ->
                      let head = String.sub raw 0 sep and body = String.sub raw (sep + 4) (String.length raw - sep - 4) in
                      let lines = String.split_on_char '\n' head in
                      let status = match lines with l :: _ -> String.trim l | [] -> "" in
                      let code = match String.split_on_char ' ' status with _ :: c :: _ -> Option.value (int_of_string_opt c) ~default:0 | _ -> 0 in
                      if code < 200 || code >= 300 then Error (Printf.sprintf "HTTP %d fetching %s" code url)
                      else
                        let chunked = List.exists (fun l ->
                          match String.split_on_char ':' (String.lowercase_ascii (String.trim l)) with
                          | "transfer-encoding" :: v :: _ -> String.trim v = "chunked" | _ -> false) lines
                        in
                        if chunked then decode_chunked body else Ok body))
      with
      | Unix.Unix_error (err, fn, _) -> Error (Printf.sprintf "HTTP %s failed: %s" fn (Unix.error_message err))
      | exn -> Error ("HTTP fetch error: " ^ Printexc.to_string exn))

let fetch_https ~timeout_s url =
  try
    let argv = [| "curl"; "-fsSL"; "--max-time"; Printf.sprintf "%.2f" (max 0.5 timeout_s);
                  "--max-filesize"; string_of_int max_fetch_bytes; url |] in
    let ic, oc, ec = Unix.open_process_args_full "curl" argv (Unix.environment ()) in
    close_out oc;
    let out = In_channel.input_all ic and err = In_channel.input_all ec in
    match Unix.close_process_full (ic, oc, ec) with
    | Unix.WEXITED 0 -> Ok out
    | _ -> Error ("HTTPS fetch failed: " ^ String.trim err)
  with exn -> Error ("HTTPS fetch error: " ^ Printexc.to_string exn)

let fetch_source ?(timeout_s = 5.0) = function
  | Static s -> Ok s
  | File path -> (
      try
        if (Unix.stat path).Unix.st_size > max_fetch_bytes then Error "source file exceeds 1 MiB limit"
        else Ok (In_channel.with_open_bin path In_channel.input_all)
      with Sys_error msg -> Error ("cannot read file: " ^ msg) | Unix.Unix_error (e, _, _) -> Error ("cannot stat file: " ^ Unix.error_message e))
  | Http_url url ->
      let u = String.trim url in
      if String.starts_with ~prefix:"https://" u then fetch_https ~timeout_s u
      else if String.starts_with ~prefix:"http://" u then fetch_http_plain ~timeout_s u
      else Error ("unsupported URL scheme: " ^ u)

let parse_one_jwk = function
  | JObject kf when Grant_jwt.has_unique_keys kf -> (
      let str k = match List.assoc_opt k kf with Some (JString s) -> Some s | _ -> None in
      let use_ok = match List.assoc_opt "use" kf with None | Some (JString "sig") -> true | _ -> false in
      let alg_ok = match List.assoc_opt "alg" kf with None | Some (JString "RS256") -> true | _ -> false in
      let kid_res = match List.assoc_opt "kid" kf with None -> Some None | Some (JString k) when k <> "" -> Some (Some k) | _ -> None in
      match (str "kty", use_ok, alg_ok, kid_res, str "n", str "e") with
      | Some "RSA", true, true, Some kid, Some n_b64, Some e_b64 -> (
          match (Grant_jwt.base64url_decode n_b64, Grant_jwt.base64url_decode e_b64) with
          | Ok n_raw, Ok e_raw ->
              let n = strip_zeros n_raw and e = strip_zeros e_raw in
              let nlen = String.length n in
              if nlen >= 128 && nlen <= 1024 && (Char.code n.[nlen - 1] land 1) = 1 && String.length e > 0 then Some { kid; n; e }
              else None
          | _ -> None)
      | _ -> None)
  | _ -> None

let parse_jwks raw =
  match Json_parser.parse raw with
  | Ok (JObject fields) when Grant_jwt.has_unique_keys fields -> (
      match List.assoc_opt "keys" fields with Some (JArray items) -> Ok (List.filter_map parse_one_jwk items) | _ -> Error "JWKS missing keys array")
  | _ -> Error "malformed JWKS JSON"

let create_cache ?(refresh_s = 300.0) ?(min_refetch_s = 5.0) source =
  { source; refresh_s = max 0.0 refresh_s; min_refetch_s = max 0.0 min_refetch_s;
    mu = Mutex.create (); keys = None; last_loaded = 0.0; last_refetch_attempt = 0.0 }

let get_cached_keys cache ?kid () =
  let now = Unix.gettimeofday () in
  let action =
    Mutex.protect cache.mu (fun () ->
      match cache.keys with
      | None -> `Load
      | Some _ when now -. cache.last_loaded >= cache.refresh_s -> `Load
      | Some ks -> (
          match kid with
          | Some k when not (List.exists (fun j -> j.kid = Some k) ks) ->
              if now -. cache.last_refetch_attempt >= cache.min_refetch_s then `Rollover else `Use ks
          | _ -> `Use ks))
  in
  match action with
  | `Use ks -> Ok ks
  | (`Load | `Rollover) as kind ->
      let fetched =
        match fetch_source cache.source with
        | Error _ as e -> e
        | Ok body -> (match parse_jwks body with Error _ as e -> e | Ok [] -> Error "JWKS contains no valid RSA signing keys" | Ok ks -> Ok ks)
      in
      let ts = Unix.gettimeofday () in
      Mutex.protect cache.mu (fun () ->
        if kind = `Rollover then cache.last_refetch_attempt <- ts;
        match fetched with
        | Ok ks -> cache.keys <- Some ks; cache.last_loaded <- ts; Ok ks
        | Error msg -> Error ("JWKS unavailable: " ^ msg))

let forbidden_headers = [ "crit"; "jwk"; "jku"; "x5u" ]

let verify_rs256_token ?(now = Int64.of_float (Unix.time ())) ?(scope_claim = "scope") ~issuer ~audience ~jwks token =
  if String.length token > 16384 then Error "token too large"
  else
    match String.split_on_char '.' token with
    | [ h_b64; p_b64; s_b64 ] -> (
        match (Grant_jwt.base64url_decode h_b64, Grant_jwt.base64url_decode p_b64, Grant_jwt.base64url_decode s_b64) with
        | Ok h_raw, Ok p_raw, Ok sig_raw -> (
            match (Json_parser.parse h_raw, Json_parser.parse p_raw) with
            | Ok (JObject hf), Ok (JObject pf as payload) when Grant_jwt.has_unique_keys hf && Grant_jwt.has_unique_keys pf ->
                let alg_ok = List.assoc_opt "alg" hf = Some (JString "RS256") in
                let safe_hdr = List.for_all (fun k -> List.assoc_opt k hf = None) forbidden_headers in
                let typ_ok = match List.assoc_opt "typ" hf with None -> true | Some (JString t) -> let tl = String.lowercase_ascii t in tl = "jwt" || tl = "at+jwt" | _ -> false in
                let kid_res = match List.assoc_opt "kid" hf with None -> Ok None | Some (JString k) when k <> "" -> Ok (Some k) | _ -> Error "invalid JWT kid header" in
                if not (alg_ok && safe_hdr && typ_ok) then Error "unsupported or unsafe RS256 JWT header"
                else (
                  match kid_res with
                  | Error _ as e -> e
                  | Ok kid ->
                      let candidates = match kid with Some k -> List.filter (fun j -> j.kid = Some k) jwks | None -> jwks in
                      let msg = h_b64 ^ "." ^ p_b64 in
                      if candidates = [] then Error "no matching JWK for token"
                      else if not (List.exists (fun k -> Crypto_rsa.verify_rs256 ~n:k.n ~e:k.e ~msg ~signature:sig_raw) candidates) then
                        Error "invalid RS256 JWT signature"
                      else (
                        match Grant_jwt.validate_claims ~issuer ~audience ~scope_claim ~now payload with
                        | Error _ as e -> e
                        | Ok actor -> (
                            match List.assoc_opt "jti" pf with
                            | None -> Ok (actor, None)
                            | Some (JString s) when String.trim s <> "" -> Ok (actor, Some s)
                            | _ -> Error "invalid JWT jti claim")))
            | _ -> Error "malformed JWT JSON")
        | _ -> Error "malformed JWT base64url")
    | _ -> Error "malformed JWT segments"

let peek_token_kid token =
  match String.split_on_char '.' token with
  | [ h_b64; _; _ ] -> (
      match Grant_jwt.base64url_decode h_b64 with
      | Ok h_raw -> (match Json_parser.parse h_raw with Ok (JObject hf) -> (match List.assoc_opt "kid" hf with Some (JString k) when k <> "" -> Some k | _ -> None) | _ -> None)
      | Error _ -> None)
  | _ -> None

let make_verifier ?scope_claim ?(now_fn = fun () -> Int64.of_float (Unix.time ())) ~issuer ~audience cache token =
  let kid = peek_token_kid token in
  match get_cached_keys cache ?kid () with
  | Error _ as e -> e
  | Ok jwks -> verify_rs256_token ~now:(now_fn ()) ?scope_claim ~issuer ~audience ~jwks token

let sign_rs256_for_test ~kid ~n ~d ~issuer ~audience ~subject ~scopes ?jti ~ttl_s ?(now = Int64.of_float (Unix.time ())) () =
  let hdr = [ ("alg", JString "RS256"); ("typ", JString "JWT") ] @ (match kid with Some k -> [ ("kid", JString k) ] | None -> []) in
  let exp = Int64.add now (Int64.of_int (max 1 ttl_s)) in
  let pay =
    [ ("iss", JString issuer); ("aud", JString audience); ("sub", JString subject);
      ("iat", JInt now); ("nbf", JInt now); ("exp", JInt exp); ("scope", JString (String.concat " " scopes)) ]
    @ (match jti with Some j -> [ ("jti", JString j) ] | None -> [])
  in
  let signing_input = Grant_jwt.base64url_encode (json_to_string (JObject hdr)) ^ "." ^ Grant_jwt.base64url_encode (json_to_string (JObject pay)) in
  match Crypto_rsa.sign_rs256 ~n ~d ~msg:signing_input with
  | Error _ as e -> e
  | Ok sig_raw -> Ok (signing_input ^ "." ^ Grant_jwt.base64url_encode sig_raw)

let rsa_oid = "\x2a\x86\x48\x86\xf7\x0d\x01\x01\x01"

let extract_pkcs1_der der =
  match Crypto_rsa.parse_der_at der 0 with
  | Error _ as e -> e
  | Ok (seq, next) when seq.tag = 0x30 && next = String.length der -> (
      match Crypto_rsa.parse_der_children seq.value with
      | Ok (_ver :: n_nd :: e_nd :: d_nd :: _) -> (
          match (Crypto_rsa.der_uint_bytes n_nd, Crypto_rsa.der_uint_bytes e_nd, Crypto_rsa.der_uint_bytes d_nd) with
          | Ok n, Ok e, Ok d ->
              let nc = strip_zeros n and ec = strip_zeros e and dc = strip_zeros d in
              let nl = String.length nc in
              if nl >= 128 && (Char.code nc.[nl - 1] land 1) = 1 && String.length ec > 0 && String.length dc > 0 then Ok (nc, ec, dc)
              else Error "invalid RSA key parameters in PEM"
          | Error e, _, _ | Ok _, Error e, _ | Ok _, Ok _, Error e -> Error e)
      | Ok _ -> Error "truncated PKCS#1 RSAPrivateKey sequence"
      | Error _ as e -> e)
  | Ok _ -> Error "expected DER SEQUENCE for PKCS#1 RSAPrivateKey"

let extract_rsa_key_from_pem pem =
  match Crypto_rsa.decode_pem ~label:"RSA PRIVATE KEY" pem with
  | Ok der -> extract_pkcs1_der der
  | Error _ -> (
      match Crypto_rsa.decode_pem ~label:"PRIVATE KEY" pem with
      | Error _ -> Error "PEM must contain RSA PRIVATE KEY (PKCS#1) or PRIVATE KEY (PKCS#8)"
      | Ok der -> (
          match Crypto_rsa.parse_der_at der 0 with
          | Ok (seq, next) when seq.tag = 0x30 && next = String.length der -> (
              match Crypto_rsa.parse_der_children seq.value with
              | Ok (_ver :: alg_seq :: priv_oct :: _) when alg_seq.tag = 0x30 && priv_oct.tag = 0x04 -> (
                  match Crypto_rsa.parse_der_children alg_seq.value with
                  | Ok (oid :: _) when oid.tag = 0x06 && oid.value = rsa_oid -> extract_pkcs1_der priv_oct.value
                  | _ -> Error "PKCS#8 private key is not rsaEncryption")
              | _ -> Error "malformed PKCS#8 PrivateKeyInfo")
          | _ -> Error "expected DER SEQUENCE for PKCS#8 PrivateKeyInfo"))
