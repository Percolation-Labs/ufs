(* Security break-tests & live 3-node Raft verification for UF-style Phase 1
   grants auth (Grant_jwt + Grant_auth + --admin-port surface separation). *)

open Recollect
open Http_json

let fail msg = Printf.eprintf "FAIL: %s\n%!" msg; exit 1
let check msg cond = if not cond then fail msg

let mk_tmp prefix =
  let p = Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "%s-%d-%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir p 0o755; p

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p)
    else Unix.unlink p

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> fail "no port")

let http_req ~port ~meth ~path ?(headers = []) ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO 4.0;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO 4.0;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let extra = String.concat "" (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers) in
    let req = Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      meth path port extra (String.length body) body in
    let rec send off = if off < String.length req then let n = Unix.write_substring fd req off (String.length req - off) in send (off + n) in
    send 0;
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec recv () = match Unix.read fd tmp 0 4096 with 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; recv () in
    recv ();
    let raw = Buffer.contents buf in
    let rec find i = if i + 3 >= String.length raw then fail "bad http" else if String.sub raw i 4 = "\r\n\r\n" then i else find (i + 1) in
    let sep = find 0 in
    let line = List.hd (String.split_on_char '\r' (String.sub raw 0 sep)) in
    (int_of_string (List.nth (String.split_on_char ' ' line) 1), String.sub raw (sep + 4) (String.length raw - sep - 4)))

let secret = "0123456789abcdef0123456789abcdef-uf-test-secret"
let sign ?(secret = secret) ?(issuer = "uf-local") ?(audience = "recollect") ?(ttl_s = 300) ?now ~sub scopes =
  match Grant_jwt.sign_hs256 ~secret ~issuer ~audience ~subject:sub ~scopes ~ttl_s ?now () with
  | Ok t -> t | Error e -> fail ("sign failed: " ^ e)

let test_crypto_rfc_vectors () =
  let d = Grant_jwt.hex_of_bytes (Grant_jwt.sha256_bytes "abc") in
  check "FIPS 180-4 SHA-256('abc')" (d = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  let mac = Grant_jwt.hex_of_bytes (Grant_jwt.hmac_sha256 ~key:"Jefe" "what do ya want for nothing?") in
  check "RFC 4231 HMAC-SHA256 test case 2" (mac = "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843");
  check "short secret refused" (Result.is_error (Grant_auth.hs256_config ~secret:"too-short" ()))

let test_jwt_and_grant_attacks () =
  let cfg = Result.get_ok (Grant_auth.hs256_config ~secret ~stream_grant:"recollect:stream:finance" ()) in
  let now = Int64.of_float (Unix.time ()) in
  let mk_req ?tok meth path =
    let headers = match tok with Some t -> [ ("authorization", "Bearer " ^ t) ] | None -> [] in
    { Http_types.meth; path; query = []; headers; body = "" }
  in
  let status_of surface r = match Grant_auth.authorize cfg ~surface r with Ok _ -> 200 | Error resp -> resp.status in
  (* Probes and static console HTML shell stay open; /v1/* fails closed *)
  check "/health open" (status_of Grant_auth.Data (mk_req "GET" "/health") = 200);
  check "/ready open" (status_of Grant_auth.Data (mk_req "GET" "/ready") = 200);
  check "GET / static console shell open on Data" (status_of Grant_auth.Data (mk_req "GET" "/") = 200);
  check "GET / hidden on Admin surface (404)" (status_of Grant_auth.Admin (mk_req "GET" "/") = 404);
  (* Out-of-range float exp/nbf overflow attack (must reject 401, never saturate to Int64.max_int) *)
  let ovf_hdr = Grant_jwt.base64url_encode {|{"alg":"HS256","typ":"JWT"}|} in
  let mk_ovf_tok body =
    let p = Grant_jwt.base64url_encode body in
    let s = Grant_jwt.base64url_encode (Grant_jwt.hmac_sha256 ~key:secret (ovf_hdr ^ "." ^ p)) in
    ovf_hdr ^ "." ^ p ^ "." ^ s
  in
  check "exp: 1e30 rejected (401)"
    (status_of Grant_auth.All (mk_req ~tok:(mk_ovf_tok {|{"iss":"uf-local","aud":"recollect","sub":"eve","exp":1e30,"scope":"recollect:read recollect:stream:finance"}|}) "GET" "/v1/keys") = 401);
  check "exp: 9.3e18 rejected (401)"
    (status_of Grant_auth.All (mk_req ~tok:(mk_ovf_tok {|{"iss":"uf-local","aud":"recollect","sub":"eve","exp":9.3e18,"scope":"recollect:read recollect:stream:finance"}|}) "GET" "/v1/keys") = 401);
  check "nbf: -1e30 rejected (401)"
    (status_of Grant_auth.All (mk_req ~tok:(mk_ovf_tok (Printf.sprintf {|{"iss":"uf-local","aud":"recollect","sub":"eve","nbf":-1e30,"exp":%Ld,"scope":"recollect:read recollect:stream:finance"}|} (Int64.add now 300L))) "GET" "/v1/keys") = 401);
  (* Missing / malformed / unknown route probing fail closed with 401 *)
  check "missing token -> 401" (status_of Grant_auth.All (mk_req "GET" "/v1/keys") = 401);
  check "unknown route without token -> 401" (status_of Grant_auth.All (mk_req "GET" "/v1/does-not-exist") = 401);
  (* alg:none attack *)
  let none_hdr = Grant_jwt.base64url_encode {|{"alg":"none","typ":"JWT"}|} in
  let good_pay = Grant_jwt.base64url_encode (Printf.sprintf {|{"iss":"uf-local","aud":"recollect","sub":"eve","exp":%Ld,"scope":"recollect:admin:membership"}|} (Int64.add now 300L)) in
  check "alg=none rejected" (status_of Grant_auth.All (mk_req ~tok:(none_hdr ^ "." ^ good_pay ^ ".") "POST" "/v1/raft/conf-change") = 401);
  (* Embedded jwk header injection attack *)
  let jwk_hdr = Grant_jwt.base64url_encode {|{"alg":"HS256","typ":"JWT","jwk":{"kty":"oct"}}|} in
  let jwk_sig = Grant_jwt.base64url_encode (Grant_jwt.hmac_sha256 ~key:secret (jwk_hdr ^ "." ^ good_pay)) in
  check "embedded jwk header rejected" (status_of Grant_auth.All (mk_req ~tok:(jwk_hdr ^ "." ^ good_pay ^ "." ^ jwk_sig) "POST" "/v1/raft/conf-change") = 401);
  (* Duplicate JSON key injection attack *)
  let dup_hdr = Grant_jwt.base64url_encode {|{"alg":"HS256","typ":"JWT"}|} in
  let dup_pay = Grant_jwt.base64url_encode (Printf.sprintf {|{"iss":"uf-local","aud":"recollect","sub":"eve","exp":%Ld,"scope":"recollect:read","scope":"recollect:admin:membership"}|} (Int64.add now 300L)) in
  let dup_sig = Grant_jwt.base64url_encode (Grant_jwt.hmac_sha256 ~key:secret (dup_hdr ^ "." ^ dup_pay)) in
  check "duplicate JSON key rejected" (status_of Grant_auth.All (mk_req ~tok:(dup_hdr ^ "." ^ dup_pay ^ "." ^ dup_sig) "POST" "/v1/raft/conf-change") = 401);
  (* Tampered payload / wrong secret / expired / future nbf / wrong iss / wrong aud *)
  let valid_w = sign ~sub:"sink" [ "recollect:write"; "recollect:stream:finance" ] in
  let parts = String.split_on_char '.' valid_w in
  let tampered = List.nth parts 0 ^ "." ^ dup_pay ^ "." ^ List.nth parts 2 in
  check "tampered payload -> 401" (status_of Grant_auth.All (mk_req ~tok:tampered "POST" "/v1/append") = 401);
  check "wrong secret -> 401" (status_of Grant_auth.All (mk_req ~tok:(sign ~secret:"zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" ~sub:"a" [ "recollect:read" ]) "GET" "/v1/keys") = 401);
  check "expired token -> 401" (status_of Grant_auth.All (mk_req ~tok:(sign ~now:(Int64.sub now 600L) ~ttl_s:10 ~sub:"a" [ "recollect:read"; "recollect:stream:finance" ]) "GET" "/v1/keys") = 401);
  check "future nbf -> 401" (status_of Grant_auth.All (mk_req ~tok:(sign ~now:(Int64.add now 600L) ~ttl_s:300 ~sub:"a" [ "recollect:read"; "recollect:stream:finance" ]) "GET" "/v1/keys") = 401);
  check "wrong iss -> 401" (status_of Grant_auth.All (mk_req ~tok:(sign ~issuer:"evil" ~sub:"a" [ "recollect:read"; "recollect:stream:finance" ]) "GET" "/v1/keys") = 401);
  check "wrong aud -> 401" (status_of Grant_auth.All (mk_req ~tok:(sign ~audience:"other" ~sub:"a" [ "recollect:read"; "recollect:stream:finance" ]) "GET" "/v1/keys") = 401);
  (* Grant isolation & stream-grant monotonic restriction *)
  let write_no_stream = sign ~sub:"sink" [ "recollect:write" ] in
  check "missing stream grant -> 403" (status_of Grant_auth.All (mk_req ~tok:write_no_stream "POST" "/v1/append") = 403);
  check "valid write + stream grant -> 200" (status_of Grant_auth.All (mk_req ~tok:valid_w "POST" "/v1/append") = 200);
  check "write token cannot read -> 403" (status_of Grant_auth.All (mk_req ~tok:valid_w "GET" "/v1/keys") = 403);
  check "write token cannot checkpoint without checkpoint grant -> 403" (status_of Grant_auth.All (mk_req ~tok:valid_w "POST" "/v1/checkpoint") = 403);
  check "write token cannot transfer-leader -> 403" (status_of Grant_auth.All (mk_req ~tok:valid_w "POST" "/v1/raft/transfer-leader") = 403);
  (* Surface isolation (--admin-port) *)
  let admin_tok = sign ~sub:"ops" [ "recollect:admin:read"; "recollect:admin:operate"; "recollect:otel:read" ] in
  check "admin path blocked on Data surface (404)" (status_of Grant_auth.Data (mk_req ~tok:admin_tok "GET" "/v1/raft/status") = 404);
  check "data path blocked on Admin surface (404)" (status_of Grant_auth.Admin (mk_req ~tok:valid_w "POST" "/v1/append") = 404);
  check "admin path allowed on Admin surface with grant" (status_of Grant_auth.Admin (mk_req ~tok:admin_tok "GET" "/v1/raft/status") = 200)

let find_recollectd () =
  List.find Sys.file_exists [ "../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let test_live_raft_with_grants_and_admin_port () =
  let dir = mk_tmp "ufs-grants-raft" and exe = find_recollectd () in
  let hports = Array.init 3 (fun _ -> free_port ()) in
  let aports = Array.init 3 (fun _ -> free_port ()) in
  let rports = Array.init 3 (fun _ -> free_port ()) in
  let peers = String.concat "," (List.init 3 (fun i -> Printf.sprintf "%d@127.0.0.1:%d" (i + 1) rports.(i))) in
  let pids = Array.make 3 0 in
  Fun.protect ~finally:(fun () ->
    Array.iter (fun p -> if p > 0 then try Unix.kill p Sys.sigkill with _ -> ()) pids;
    Unix.sleepf 0.15; rm_rf dir) (fun () ->
    for i = 0 to 2 do
      let ndir = Filename.concat dir (Printf.sprintf "n%d" (i + 1)) in
      Unix.mkdir ndir 0o755;
      let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
      let args = [| exe; "--host"; "127.0.0.1"; "--port"; string_of_int hports.(i);
                    "--admin-host"; "127.0.0.1"; "--admin-port"; string_of_int aports.(i);
                    "--auth-mode"; "dev-hs256"; "--auth-secret"; secret;
                    "--auth-stream-grant"; "recollect:stream:uf.events";
                    "--dir"; ndir; "--stream"; "uf.events";
                    "--raft-id"; string_of_int (i + 1); "--raft-port"; string_of_int rports.(i);
                    "--raft-lineage"; "grants-raft-v1"; "--raft-peers"; peers |] in
      let pid = Unix.create_process exe args dn dn dn in Unix.close dn; pids.(i) <- pid
    done;
    let deadline = Unix.gettimeofday () +. 10.0 in
    let rec wait_ready () =
      let ok = Array.for_all (fun p -> try fst (http_req ~port:p ~meth:"GET" ~path:"/ready" ()) = 200 with _ -> false) hports in
      if ok then () else if Unix.gettimeofday () >= deadline then fail "3-node auth cluster /ready timeout"
      else (Unix.sleepf 0.1; wait_ready ())
    in
    wait_ready ();
    let sink_tok = sign ~sub:"uf-subscription:v1:[\"prod\",\"readings\"]" [ "recollect:write"; "recollect:stream:uf.events" ] in
    let reader_tok = sign ~sub:"reader" [ "recollect:read"; "recollect:stream:uf.events" ] in
    let ops_tok = sign ~sub:"ops" [ "recollect:admin:read"; "recollect:admin:operate"; "recollect:admin:faults"; "recollect:otel:read" ] in
    (* Static HTML console shell GET / works without token on data port while /v1/* enforces auth *)
    let c_root, b_root = http_req ~port:hports.(0) ~meth:"GET" ~path:"/" () in
    check "GET / returns 200 static HTML without token on data port" (c_root = 200 && String.length b_root > 100);
    let has_sub hay needle =
      let hl = String.length hay and nl = String.length needle in
      let rec f i = if i + nl > hl then false else if String.sub hay i nl = needle then true else f (i + 1) in
      f 0
    in
    check "GET / console includes bearer token input" (has_sub b_root "auth-token" && has_sub b_root "Authorization");
    check "GET / returns 404 on admin port" (fst (http_req ~port:aports.(0) ~meth:"GET" ~path:"/" ()) = 404);
    (* Admin routes hidden on data port *)
    check "/v1/raft/status returns 404 on data port" (fst (http_req ~port:hports.(0) ~meth:"GET" ~path:"/v1/raft/status" ~headers:[ ("Authorization", "Bearer " ^ ops_tok) ] ()) = 404);
    (* Admin port enforces auth and grants *)
    check "/v1/raft/status without token -> 401 on admin port" (fst (http_req ~port:aports.(0) ~meth:"GET" ~path:"/v1/raft/status" ()) = 401);
    check "/v1/raft/status with sink token -> 403 on admin port" (fst (http_req ~port:aports.(0) ~meth:"GET" ~path:"/v1/raft/status" ~headers:[ ("Authorization", "Bearer " ^ sink_tok) ] ()) = 403);
    check "/v1/raft/status with ops token -> 200 on admin port" (fst (http_req ~port:aports.(0) ~meth:"GET" ~path:"/v1/raft/status" ~headers:[ ("Authorization", "Bearer " ^ ops_tok) ] ()) = 200);
    (* Fault API remains double-gated (403 even with recollect:admin:faults when --raft-fault-api is omitted) *)
    check "fault API double-gated 403 even with grant" (fst (http_req ~port:aports.(0) ~meth:"POST" ~path:"/v1/raft/faults" ~headers:[ ("Authorization", "Bearer " ^ ops_tok) ] ~body:{|{"paused":true}|} ()) = 403);
    (* UF sink write succeeds on data port, forwarded across Raft cluster, readable by reader token *)
    let body = json_to_string (JObject [
      ("request_id", JString "uf-grants-1"); ("schema", JString "uf.topic:readings@1");
      ("author", JString "uf-subscription:v1:[\"prod\",\"readings\"]"); ("entity_type", JString "sensor");
      ("key", JString "s1"); ("valid_from_ms", JInt 1000L); ("payload", JString "42") ]) in
    check "unauthenticated append -> 401" (fst (http_req ~port:hports.(0) ~meth:"POST" ~path:"/v1/append" ~body ()) = 401);
    check "reader token append -> 403" (fst (http_req ~port:hports.(0) ~meth:"POST" ~path:"/v1/append" ~headers:[ ("Authorization", "Bearer " ^ reader_tok) ] ~body ()) = 403);
    check "sink token append -> 200" (fst (http_req ~port:hports.(1) ~meth:"POST" ~path:"/v1/append" ~headers:[ ("Authorization", "Bearer " ^ sink_tok) ] ~body ()) = 200);
    check "sink token read -> 403" (fst (http_req ~port:hports.(2) ~meth:"GET" ~path:"/v1/entity?type=sensor&key=s1" ~headers:[ ("Authorization", "Bearer " ^ sink_tok) ] ()) = 403);
    let rc, rb = http_req ~port:hports.(2) ~meth:"GET" ~path:"/v1/entity?type=sensor&key=s1" ~headers:[ ("Authorization", "Bearer " ^ reader_tok) ] () in
    check "reader token linearizable read on node 3 -> 200" (rc = 200);
    check "reader sees committed payload" (match Json_parser.parse rb with Ok (JObject fs) -> List.assoc_opt "payload" fs = Some (JString "42") | _ -> false))

let () =
  Random.self_init ();
  test_crypto_rfc_vectors ();
  test_jwt_and_grant_attacks ();
  test_live_raft_with_grants_and_admin_port ();
  Printf.printf "PASS: Phase 1 UF grants auth (RFC crypto, JWT attacks, grant/stream isolation, --admin-port, live 3-node Raft)\n%!"
