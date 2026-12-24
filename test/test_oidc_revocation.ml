(* End-to-end tests for OIDC/JWKS (RS256), live grant revocation,
   and author-to-subject provenance binding using real 2048-bit OpenSSL keys. *)

open Recollect
open Http_json

let fail msg = Printf.eprintf "FAIL: %s\n%!" msg; exit 1
let check msg cond = if not cond then fail msg

let mk_tmp () =
  let p = Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "ufs-oidc-%d-%06x" (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir p 0o700; p

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p)
    else Unix.unlink p

let run_cmd_out argv =
  let ic, oc, ec = Unix.open_process_args_full argv.(0) argv (Unix.environment ()) in
  close_out oc;
  let out = In_channel.input_all ic and err = In_channel.input_all ec in
  match Unix.close_process_full (ic, oc, ec) with
  | Unix.WEXITED 0 -> out
  | _ -> fail (Printf.sprintf "command %s failed: %s" argv.(0) err)

let gen_rsa_2048 dir name =
  let path = Filename.concat dir (name ^ ".pem") in
  ignore (run_cmd_out [| "openssl"; "genpkey"; "-algorithm"; "RSA"; "-pkeyopt"; "rsa_keygen_bits:2048"; "-out"; path |]);
  let pem = In_channel.with_open_bin path In_channel.input_all in
  match Grant_jwks.extract_rsa_key_from_pem pem with
  | Ok (n, e, d) -> (path, n, e, d)
  | Error err -> fail ("extract_rsa_key_from_pem failed: " ^ err)

let openssl_sign_rs256 ~pem_path msg =
  let ic, oc, ec = Unix.open_process_args_full "openssl"
    [| "openssl"; "dgst"; "-sha256"; "-sign"; pem_path |] (Unix.environment ()) in
  output_string oc msg; close_out oc;
  let sig_raw = In_channel.input_all ic and err = In_channel.input_all ec in
  match Unix.close_process_full (ic, oc, ec) with
  | Unix.WEXITED 0 -> sig_raw
  | _ -> fail ("openssl dgst -sign failed: " ^ err)

let jwk_json ~kid ~n ~e =
  JObject [ ("kty", JString "RSA"); ("use", JString "sig"); ("alg", JString "RS256");
            ("kid", JString kid); ("n", JString (Grant_jwt.base64url_encode n));
            ("e", JString (Grant_jwt.base64url_encode e)) ]

let jwks_json keys = json_to_string (JObject [ ("keys", JArray keys) ])

type mock_http = {
  port : int;
  stop : bool Atomic.t;
  mu : Mutex.t;
  mutable jwks_body : (int * string);
  mutable rev_body : (int * string);
  mutable jwks_hits : int;
  mutable thread : Thread.t option;
}

let start_mock_http ~jwks ~rev =
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt srv Unix.SO_REUSEADDR true;
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen srv 16;
  let port = match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> fail "no port" in
  let st = { port; stop = Atomic.make false; mu = Mutex.create ();
             jwks_body = (200, jwks); rev_body = (200, rev); jwks_hits = 0; thread = None } in
  let serve_one fd =
    Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
      Unix.setsockopt_float fd Unix.SO_RCVTIMEO 2.0;
      let buf = Bytes.create 2048 in
      let n = try Unix.read fd buf 0 2048 with _ -> 0 in
      let req = Bytes.sub_string buf 0 n in
      let path =
        match String.split_on_char '\r' req with
        | line :: _ -> (match String.split_on_char ' ' line with _ :: p :: _ -> p | _ -> "/")
        | [] -> "/"
      in
      let code, body =
        Mutex.protect st.mu (fun () ->
          if path = "/.well-known/jwks.json" then (st.jwks_hits <- st.jwks_hits + 1; st.jwks_body)
          else if path = "/revocations.json" then st.rev_body
          else (404, {|{"error":"not found"}|}))
      in
      let resp = Printf.sprintf
        "HTTP/1.1 %d OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
        code (String.length body) body in
      ignore (Unix.write_substring fd resp 0 (String.length resp)))
  in
  let rec loop () =
    if not (Atomic.get st.stop) then (
      let rd, _, _ = try Unix.select [ srv ] [] [] 0.05 with Unix.Unix_error _ -> ([], [], []) in
      (match rd with
       | _ :: _ -> (try let fd, _ = Unix.accept srv in serve_one fd with Unix.Unix_error _ -> ())
       | [] -> ());
      loop ())
    else (try Unix.close srv with Unix.Unix_error _ -> ())
  in
  st.thread <- Some (Thread.create loop ());
  st

let stop_mock_http srv =
  Atomic.set srv.stop true;
  Option.iter Thread.join srv.thread

let sign_raw_jwt ~n ~d hdr_json pay_json =
  let si = Grant_jwt.base64url_encode hdr_json ^ "." ^ Grant_jwt.base64url_encode pay_json in
  match Crypto_rsa.sign_rs256 ~n ~d ~msg:si with
  | Ok s -> si ^ "." ^ Grant_jwt.base64url_encode s
  | Error e -> fail ("sign_rs256 failed: " ^ e)

let () =
  Random.self_init ();
  let dir = mk_tmp () in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let pem1, n1, e1, d1 = gen_rsa_2048 dir "key1" in
    let _pem2, n2, e2, d2 = gen_rsa_2048 dir "key2" in

    (* 1. Real OpenSSL RS256 signature verified by Crypto_rsa.verify_rs256 *)
    let msg = "recollect-rs256-openssl-interop-payload" in
    let sig_ossl = openssl_sign_rs256 ~pem_path:pem1 msg in
    check "OpenSSL RS256 signature verifies" (Crypto_rsa.verify_rs256 ~n:n1 ~e:e1 ~msg ~signature:sig_ossl);
    let bad_sig = Bytes.of_string sig_ossl in
    Bytes.set bad_sig 10 (Char.chr (Char.code (Bytes.get bad_sig 10) lxor 0x01));
    check "tampered OpenSSL signature rejected"
      (not (Crypto_rsa.verify_rs256 ~n:n1 ~e:e1 ~msg ~signature:(Bytes.unsafe_to_string bad_sig)));
    check "wrong key rejects OpenSSL signature"
      (not (Crypto_rsa.verify_rs256 ~n:n2 ~e:e2 ~msg ~signature:sig_ossl));

    (* parse_jwks filtering & source_of_string *)
    let mixed_jwks = jwks_json [
      jwk_json ~kid:"kid-1" ~n:n1 ~e:e1;
      JObject [ ("kty", JString "EC"); ("kid", JString "ec-1") ];
      JObject [ ("kty", JString "RSA"); ("use", JString "enc"); ("kid", JString "enc-1");
                ("n", JString (Grant_jwt.base64url_encode n2)); ("e", JString (Grant_jwt.base64url_encode e2)) ];
      JObject [ ("kty", JString "RSA"); ("alg", JString "RS512"); ("kid", JString "rs512-1");
                ("n", JString (Grant_jwt.base64url_encode n2)); ("e", JString (Grant_jwt.base64url_encode e2)) ];
    ] in
    (match Grant_jwks.parse_jwks mixed_jwks with
     | Ok [ k ] -> check "filtered to single valid RS256 sig JWK" (k.kid = Some "kid-1")
     | _ -> fail "expected exactly 1 filtered RSA JWK");
    check "source_of_string http" (Grant_jwks.source_of_string "http://127.0.0.1/j" = Http_url "http://127.0.0.1/j");
    check "source_of_string file://" (Grant_jwks.source_of_string "file:///tmp/k.json" = File "/tmp/k.json");
    check "source_of_string raw path" (Grant_jwks.source_of_string "/tmp/k.json" = File "/tmp/k.json");

    (* 2. Live HTTP JWKS cache + key rotation (kid-1 -> kid-2) *)
    let srv = start_mock_http
      ~jwks:(jwks_json [ jwk_json ~kid:"kid-1" ~n:n1 ~e:e1 ])
      ~rev:{|{"revoked_subjects":[],"revoked_jtis":[],"not_before_by_subject":{}}|} in
    Fun.protect ~finally:(fun () -> stop_mock_http srv) (fun () ->
      let issuer = "https://idp.uf.local" and audience = "recollect" in
      let now = Int64.of_float (Unix.time ()) in
      let jwks_url = Printf.sprintf "http://127.0.0.1:%d/.well-known/jwks.json" srv.port in
      let rev_url = Printf.sprintf "http://127.0.0.1:%d/revocations.json" srv.port in
      let cache = Grant_jwks.create_cache ~refresh_s:60.0 ~min_refetch_s:0.01 (Grant_jwks.source_of_string jwks_url) in
      let jwks_verifier = Grant_jwks.make_verifier ~issuer ~audience cache in

      let tok1 = Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-1") ~n:n1 ~d:d1
        ~issuer ~audience ~subject:"alice" ~scopes:[ "recollect:write"; "recollect:read" ] ~jti:"jti-1" ~ttl_s:300 ~now ()) in
      (match jwks_verifier tok1 with
       | Ok (a, Some "jti-1") -> check "verified alice via HTTP JWKS" (a.subject = "alice")
       | _ -> fail "expected valid RS256 verification via kid-1");
      (* Cached hit should not refetch *)
      let hits_before = Mutex.protect srv.mu (fun () -> srv.jwks_hits) in
      check "second verify uses cache" (Result.is_ok (jwks_verifier tok1));
      check "no extra HTTP fetch on cache hit" (Mutex.protect srv.mu (fun () -> srv.jwks_hits) = hits_before);

      (* Rotate JWKS server to kid-2 and verify a kid-2 token -> automatic refresh *)
      Mutex.protect srv.mu (fun () -> srv.jwks_body <- (200, jwks_json [ jwk_json ~kid:"kid-2" ~n:n2 ~e:e2 ]));
      let tok2 = Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2
        ~issuer ~audience ~subject:"bob" ~scopes:[ "recollect:write" ] ~jti:"jti-2" ~ttl_s:300 ~now ()) in
      (match jwks_verifier tok2 with
       | Ok (a, Some "jti-2") -> check "key rotation auto-refreshed kid-2" (a.subject = "bob")
       | Error e -> fail ("key rotation failed: " ^ e)
       | _ -> fail "unexpected jti for kid-2");

      (* 3. Attack rejections *)
      let jwks2 = [ { Grant_jwks.kid = Some "kid-2"; n = n2; e = e2 } ] in
      let verify2 tok = Grant_jwks.verify_rs256_token ~now ~issuer ~audience ~jwks:jwks2 tok in
      let valid_pay = Printf.sprintf {|{"iss":"%s","aud":"%s","sub":"eve","iat":%Ld,"nbf":%Ld,"exp":%Ld,"scope":"recollect:write"}|}
        issuer audience now now (Int64.add now 300L) in
      check "at+jwt typ accepted"
        (Result.is_ok (verify2 (sign_raw_jwt ~n:n2 ~d:d2 {|{"alg":"RS256","typ":"at+jwt","kid":"kid-2"}|} valid_pay)));
      check "alg:none rejected"
        (Result.is_error (verify2 (Grant_jwt.base64url_encode {|{"alg":"none","typ":"JWT"}|} ^ "." ^ Grant_jwt.base64url_encode valid_pay ^ ".")));
      List.iter (fun (label, hdr) ->
        check (label ^ " rejected") (Result.is_error (verify2 (sign_raw_jwt ~n:n2 ~d:d2 hdr valid_pay))))
        [ ("jku injection", {|{"alg":"RS256","kid":"kid-2","jku":"https://evil.test/jwks.json"}|});
          ("jwk injection", {|{"alg":"RS256","kid":"kid-2","jwk":{"kty":"RSA"}}|});
          ("x5u injection", {|{"alg":"RS256","kid":"kid-2","x5u":"https://evil.test/cert.pem"}|});
          ("crit header", {|{"alg":"RS256","kid":"kid-2","crit":["exp"]}|});
          ("bad typ", {|{"alg":"RS256","kid":"kid-2","typ":"evil"}|});
          ("dup header key", {|{"alg":"RS256","alg":"RS256","kid":"kid-2"}|}) ];
      (* HS256 downgrade attack signed with RSA modulus bytes *)
      let hs_tok = Result.get_ok (Grant_jwt.sign_hs256 ~secret:n2 ~issuer ~audience ~subject:"eve" ~scopes:[ "recollect:write" ] ~ttl_s:300 ~now ()) in
      check "HS256 downgrade rejected" (Result.is_error (verify2 hs_tok));
      (* Wrong iss / aud / expired / future nbf / duplicate JSON keys *)
      check "wrong iss rejected" (Result.is_error (verify2 (Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2 ~issuer:"evil" ~audience ~subject:"eve" ~scopes:[] ~ttl_s:300 ~now ()))));
      check "wrong aud rejected" (Result.is_error (verify2 (Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2 ~issuer ~audience:"other" ~subject:"eve" ~scopes:[] ~ttl_s:300 ~now ()))));
      check "expired exp rejected" (Result.is_error (verify2 (Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2 ~issuer ~audience ~subject:"eve" ~scopes:[] ~ttl_s:10 ~now:(Int64.sub now 60L) ()))));
      check "future nbf rejected" (Result.is_error (verify2 (Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2 ~issuer ~audience ~subject:"eve" ~scopes:[] ~ttl_s:300 ~now:(Int64.add now 60L) ()))));
      let dup_pay = Printf.sprintf {|{"iss":"%s","aud":"%s","sub":"eve","sub":"admin","exp":%Ld}|} issuer audience (Int64.add now 300L) in
      check "duplicate payload JSON key rejected"
        (Result.is_error (verify2 (sign_raw_jwt ~n:n2 ~d:d2 {|{"alg":"RS256","kid":"kid-2"}|} dup_pay)));

      (* 4. Live revocation via HTTP revocation list + fail-closed *)
      let rev = Grant_revocation.create ~refresh_s:0.05 ~grace_s:0.05 (Grant_jwks.source_of_string rev_url) in
      let wrapped = Grant_revocation.wrap_verifier ~revocation:rev jwks_verifier in
      check "non-revoked token passes wrapped verifier" (Result.is_ok (wrapped tok2));

      (* Revoke subject bob *)
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (200, {|{"revoked_subjects":["bob"],"revoked_jtis":[],"not_before_by_subject":{}}|}));
      Unix.sleepf 0.07;
      check "revoked subject rejected" (Result.is_error (wrapped tok2));

      (* Revoke jti-2 specifically *)
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (200, {|{"revoked_subjects":[],"revoked_jtis":["jti-2"],"not_before_by_subject":{}}|}));
      Unix.sleepf 0.07;
      check "revoked jti rejected" (Result.is_error (wrapped tok2));
      let tok3 = Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2
        ~issuer ~audience ~subject:"carol" ~scopes:[ "recollect:write" ] ~jti:"jti-3" ~ttl_s:300 ~now:(Int64.sub now 30L) ()) in
      check "unrevoked carol allowed" (Result.is_ok (wrapped tok3));

      (* not_before_by_subject cutoff rejects older token, allows freshly minted token *)
      let cutoff = Int64.sub now 10L in
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (200, Printf.sprintf {|{"revoked_subjects":[],"revoked_jtis":[],"not_before_by_subject":{"carol":%Ld}}|} cutoff));
      Unix.sleepf 0.07;
      check "not_before_by_subject rejects older token" (Result.is_error (wrapped tok3));
      let tok3_fresh = Result.get_ok (Grant_jwks.sign_rs256_for_test ~kid:(Some "kid-2") ~n:n2 ~d:d2
        ~issuer ~audience ~subject:"carol" ~scopes:[ "recollect:write" ] ~jti:"jti-3b" ~ttl_s:300 ~now ()) in
      check "not_before_by_subject allows newer token" (Result.is_ok (wrapped tok3_fresh));

      (* Fail-closed when revocation source returns corrupt JSON past grace window *)
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (200, "{corrupt json"));
      Unix.sleepf 0.14;
      check "corrupt revocation source fails closed" (Result.is_error (wrapped tok3_fresh));

      (* Fail-closed when revocation source is unreachable (HTTP 500) *)
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (500, "down"));
      Unix.sleepf 0.14;
      check "down revocation source fails closed" (Result.is_error (wrapped tok3_fresh));

      (* Introspection hook: fail-closed + TTL caching *)
      let calls = ref 0 in
      let hook = Grant_revocation.create_with_hook ~ttl_s:0.1 (fun a ~jti:_ -> incr calls; if a.subject = "carol" then Ok () else Error "denied") in
      let carol_actor = { Grant_jwt.subject = "carol"; scopes = [ "recollect:write" ]; expires = Int64.add now 300L } in
      check "hook allows carol" (Result.is_ok (Grant_revocation.check hook carol_actor ~jti:None));
      check "hook cached within TTL" (Result.is_ok (Grant_revocation.check hook carol_actor ~jti:None) && !calls = 1);
      Unix.sleepf 0.12;
      check "hook re-evaluated after TTL" (Result.is_ok (Grant_revocation.check hook carol_actor ~jti:None) && !calls = 2);
      let fail_hook = Grant_revocation.create_with_hook (fun _ ~jti:_ -> failwith "upstream boom") in
      check "throwing hook fails closed" (Result.is_error (Grant_revocation.check fail_hook carol_actor ~jti:None));

      (* 5. Author-to-subject provenance binding *)
      check "matching author=sub passes" (Result.is_ok (Grant_revocation.check_author_binding ~actor:carol_actor ~author:"carol"));
      check "spoofed author<>sub rejected" (Result.is_error (Grant_revocation.check_author_binding ~actor:carol_actor ~author:"alice"));
      check "empty author rejected" (Result.is_error (Grant_revocation.check_author_binding ~actor:carol_actor ~author:"   "));
      let imp_actor = { carol_actor with scopes = [ "recollect:write"; "recollect:impersonate" ] } in
      check "recollect:impersonate allows different author"
        (Result.is_ok (Grant_revocation.check_author_binding ~actor:imp_actor ~author:"alice"));

      (* End-to-end Grant_auth.Custom wiring *)
      Mutex.protect srv.mu (fun () -> srv.rev_body <- (200, {|{"revoked_subjects":[],"revoked_jtis":[],"not_before_by_subject":{}}|}));
      let auth_cfg = { Grant_auth.mode = Grant_auth.Custom wrapped; stream_grant = None; bind_author = false } in
      let req = { Http_types.meth = "POST"; path = "/v1/append"; query = [];
                  headers = [ ("authorization", "Bearer " ^ tok3_fresh) ]; body = "" } in
      (match Grant_auth.authorize auth_cfg ~surface:Grant_auth.Data req with
       | Ok (Some a) -> check "Grant_auth.Custom authorized carol" (a.subject = "carol")
       | _ -> fail "Grant_auth.Custom failed on valid RS256 token")));
  Printf.printf "PASS: OIDC/JWKS RS256 + live revocation + author provenance binding\n%!"
