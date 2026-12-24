(* Tests for Raft_x509 and Raft_peer_sec using real OpenSSL X.509 v3 certs
   with SPIFFE SANs over real loopback TCP sockets. *)

open Recollect

let fail fmt = Printf.ksprintf failwith fmt
let assert_eq a b msg = if a <> b then fail "%s" msg
let assert_ok msg = function Ok v -> v | Error e -> fail "%s: unexpected Error (%s)" msg e
let assert_err_contains msg sub = function
  | Ok _ -> fail "%s: expected Error containing %S, got Ok" msg sub
  | Error e ->
      let n = String.length e and m = String.length sub in
      let rec has i = if i + m > n then false else if String.sub e i m = sub then true else has (i + 1) in
      if not (has 0) then fail "%s: expected Error containing %S, got %S" msg sub e

let has_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec loop i = if i + m > n then false else if String.sub hay i m = needle then true else loop (i + 1) in
  loop 0

let run_cmd cmd =
  match Sys.command cmd with 0 -> () | rc -> fail "command failed (%d): %s" rc cmd

let write_file path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)
let read_file path = In_channel.with_open_bin path In_channel.input_all
let close_q fd = try Unix.close fd with Unix.Unix_error _ -> ()

let make_tcp_pair () =
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt srv Unix.SO_REUSEADDR true;
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen srv 4;
  let port = match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> assert false in
  let cli = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt cli Unix.TCP_NODELAY true;
  Unix.connect cli (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let acc, _ = Unix.accept srv in
  Unix.setsockopt acc Unix.TCP_NODELAY true;
  close_q srv;
  (cli, acc)

let gen_ca dir name =
  let key = Filename.concat dir (name ^ ".key")
  and crt = Filename.concat dir (name ^ ".crt")
  and ext = Filename.concat dir (name ^ ".cnf") in
  write_file ext
    "[req]\ndistinguished_name=dn\nx509_extensions=v3_ca\nprompt=no\n\
     [dn]\nCN=Recollect-Test-CA\n\
     [v3_ca]\nbasicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\n";
  run_cmd (Printf.sprintf "openssl req -x509 -newkey rsa:2048 -nodes -sha256 -days 365 -keyout %s -out %s -config %s 2>/dev/null" key crt ext);
  (crt, key)

let gen_leaf dir ~ca_crt ~ca_key ~name ~san ?(pkcs8 = false) () =
  let key = Filename.concat dir (name ^ ".key")
  and csr = Filename.concat dir (name ^ ".csr")
  and crt = Filename.concat dir (name ^ ".crt")
  and ext = Filename.concat dir (name ^ ".ext") in
  write_file ext (Printf.sprintf "basicConstraints=CA:FALSE\nkeyUsage=digitalSignature\nsubjectAltName=URI:%s\n" san);
  run_cmd (Printf.sprintf "openssl genrsa -out %s 2048 2>/dev/null" key);
  run_cmd (Printf.sprintf "openssl req -new -key %s -subj '/CN=%s' -out %s 2>/dev/null" key name csr);
  run_cmd (Printf.sprintf "openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial -sha256 -days 30 -extfile %s -out %s 2>/dev/null"
             csr ca_crt ca_key ext crt);
  if pkcs8 then (
    let p8 = Filename.concat dir (name ^ ".p8") in
    run_cmd (Printf.sprintf "openssl pkcs8 -topk8 -nocrypt -in %s -out %s 2>/dev/null" key p8);
    (crt, p8))
  else (crt, key)

let gen_ca_dated_leaf dir ~ca_crt ~ca_key ~name ~san ~start_dt ~end_dt =
  let cadir = Filename.concat dir ("ca_" ^ name) in
  Unix.mkdir cadir 0o700;
  write_file (Filename.concat cadir "index.txt") "";
  write_file (Filename.concat cadir "serial") "1000\n";
  let cnf = Filename.concat cadir "ca.cnf" in
  write_file cnf
    (Printf.sprintf
       "[ca]\ndefault_ca=myca\n[myca]\ndir=%s\ndatabase=$dir/index.txt\nnew_certs_dir=$dir\n\
        serial=$dir/serial\ncertificate=%s\nprivate_key=%s\ndefault_md=sha256\npolicy=pol\n\
        [pol]\ncommonName=supplied\n[ext]\nbasicConstraints=CA:FALSE\nsubjectAltName=URI:%s\n"
       cadir ca_crt ca_key san);
  let key = Filename.concat dir (name ^ ".key")
  and csr = Filename.concat dir (name ^ ".csr")
  and crt = Filename.concat dir (name ^ ".crt") in
  run_cmd (Printf.sprintf "openssl genrsa -out %s 2048 2>/dev/null" key);
  run_cmd (Printf.sprintf "openssl req -new -key %s -subj '/CN=%s' -out %s 2>/dev/null" key name csr);
  run_cmd (Printf.sprintf "openssl ca -batch -config %s -extensions ext -startdate %s -enddate %s -in %s -out %s 2>/dev/null"
             cnf start_dt end_dt csr crt);
  (crt, key)

let run_pair client_fn server_fn =
  let cli, acc = make_tcp_pair () in
  let s_res = ref (Error "server did not finish") in
  let th = Thread.create (fun () ->
      Fun.protect ~finally:(fun () -> close_q acc) (fun () -> s_res := server_fn acc)) () in
  let c_res = Fun.protect ~finally:(fun () -> close_q cli) (fun () -> client_fn cli) in
  Thread.join th;
  (c_res, !s_res)

(* Runs an authenticated handshake through a transparent byte proxy, then lets
   [mitm_fn ~from_client ~to_server] intercept/tamper/replay encrypted frames on the wire! *)
let run_with_mitm c_cfg s_cfg ~expected_peer_id ~client_fn ~server_fn ~mitm_fn =
  let c_end, p_cli = make_tcp_pair () and p_srv, s_end = make_tcp_pair () in
  let fwd_hs src dst =
    let hdr = Bytes.create 4 in
    if not (Raft_transport_wire.read_exact src hdr 0 4) then failwith "proxy hs eof";
    let n = Int32.to_int (Bytes.get_int32_be hdr 0) in
    let body = Bytes.create n in
    if not (Raft_transport_wire.read_exact src body 0 n) then failwith "proxy hs body eof";
    Raft_transport_wire.write_all dst hdr 0 4;
    Raft_transport_wire.write_all dst body 0 n
  in
  let proxy_th = Thread.create (fun () ->
      Fun.protect ~finally:(fun () -> close_q p_cli; close_q p_srv) (fun () ->
          fwd_hs p_cli p_srv; fwd_hs p_srv p_cli; fwd_hs p_cli p_srv;
          mitm_fn ~from_client:p_cli ~to_server:p_srv)) () in
  let s_res = ref (Error "uninitialized") in
  let srv_th = Thread.create (fun () ->
      Fun.protect ~finally:(fun () -> close_q s_end) (fun () ->
          s_res := Result.bind (Raft_peer_sec.handshake_server s_cfg s_end) server_fn)) () in
  let c_res = Fun.protect ~finally:(fun () -> close_q c_end) (fun () ->
      Result.bind (Raft_peer_sec.handshake_client c_cfg ~expected_peer_id c_end) client_fn) in
  Thread.join proxy_th; Thread.join srv_th;
  (c_res, !s_res)

let read_raw_enc_frame fd =
  let hdr = Bytes.create 17 in
  if not (Raft_transport_wire.read_exact fd hdr 0 17) then failwith "mitm frame hdr eof";
  let len = Int32.to_int (Bytes.get_int32_be hdr 13) in
  let rest = Bytes.create (len + 32) in
  if not (Raft_transport_wire.read_exact fd rest 0 (len + 32)) then failwith "mitm frame body eof";
  Bytes.cat hdr rest

let test_spiffe_and_x509 tmp =
  assert_eq (Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:42L)
    "spiffe://recollect/cluster/prod/node/42" "spiffe_uri";
  assert_eq (Raft_x509.parse_spiffe_uri "spiffe://recollect/cluster/prod/node/7") (Some ("prod", 7L)) "parse ok";
  List.iter (fun bad -> assert_eq (Raft_x509.parse_spiffe_uri bad) None ("bad spiffe: " ^ bad))
    [ "spiffe://other/cluster/prod/node/1"; "spiffe://recollect/cluster/prod/node/0";
      "spiffe://recollect/cluster/prod/node/-3"; "spiffe://recollect/cluster/prod/node/01";
      "spiffe://recollect/cluster//node/1"; "spiffe://recollect/cluster/a/b/node/1" ];
  let ca_crt, ca_key = gen_ca tmp "ca" in
  let rogue_ca_crt, rogue_ca_key = gen_ca tmp "rogue_ca" in
  let n1_crt, n1_key = gen_leaf tmp ~ca_crt ~ca_key ~name:"node1" ~san:(Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:1L) () in
  let n2_crt, n2_key = gen_leaf tmp ~ca_crt ~ca_key ~name:"node2" ~san:(Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:2L) ~pkcs8:true () in
  let wl_crt, wl_key = gen_leaf tmp ~ca_crt ~ca_key ~name:"wrong_lin" ~san:(Raft_x509.spiffe_uri ~lineage:"staging" ~node_id:2L) () in
  let rn_crt, rn_key = gen_leaf tmp ~ca_crt:rogue_ca_crt ~ca_key:rogue_ca_key ~name:"rogue_n2" ~san:(Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:2L) () in
  let exp_crt, exp_key = gen_ca_dated_leaf tmp ~ca_crt ~ca_key ~name:"expired"
      ~san:(Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:9L) ~start_dt:"20200101000000Z" ~end_dt:"20200102000000Z" in
  let gt_crt, _ = gen_ca_dated_leaf tmp ~ca_crt ~ca_key ~name:"gen_time"
      ~san:(Raft_x509.spiffe_uri ~lineage:"prod" ~node_id:8L) ~start_dt:"20250101000000Z" ~end_dt:"20550101000000Z" in
  let ca = assert_ok "parse ca" (Raft_x509.parse_cert_pem (read_file ca_crt)) in
  let n1 = assert_ok "parse n1" (Raft_x509.parse_cert_pem (read_file n1_crt)) in
  let exp = assert_ok "parse exp" (Raft_x509.parse_cert_pem (read_file exp_crt)) in
  let gt = assert_ok "parse gt" (Raft_x509.parse_cert_pem (read_file gt_crt)) in
  assert_eq ca.is_ca true "ca.is_ca";
  assert_eq n1.is_ca false "leaf.is_ca";
  assert_eq gt.not_after 2682374400L "GeneralizedTime 2055-01-01T00:00:00Z epoch";
  assert_eq (assert_ok "verify n1" (Raft_x509.verify_peer_cert ~ca ~expected_lineage:"prod" ~expected_node_id:1L n1)) 1L "n1 id";
  assert_err_contains "expired real cert" "expired" (Raft_x509.verify_peer_cert ~ca ~expected_lineage:"prod" exp);
  assert_err_contains "past not_after" "expired" (Raft_x509.verify_peer_cert ~now:(Int64.succ n1.not_after) ~ca ~expected_lineage:"prod" n1);
  assert_err_contains "before not_before" "expired" (Raft_x509.verify_peer_cert ~now:(Int64.pred n1.not_before) ~ca ~expected_lineage:"prod" n1);
  assert_err_contains "ca as leaf" "must not be a CA" (Raft_x509.verify_peer_cert ~ca ~expected_lineage:"prod" ca);
  assert_err_contains "leaf as ca" "CA=true" (Raft_x509.verify_peer_cert ~ca:n1 ~expected_lineage:"prod" n1);
  assert_err_contains "mismatched key" "does not match" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:n1_crt ~key_path:n2_key ~lineage:"prod" ~self_id:1L);
  assert_err_contains "expired load_config" "expired" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:exp_crt ~key_path:exp_key ~lineage:"prod" ~self_id:9L);
  (ca_crt, rogue_ca_crt, (n1_crt, n1_key), (n2_crt, n2_key), (wl_crt, wl_key), (rn_crt, rn_key), (exp_crt, exp_key))

let () =
  let tmp = Printf.sprintf "/tmp/recollect_peer_sec_test_%d" (Unix.getpid ()) in
  Unix.mkdir tmp 0o700;
  Fun.protect ~finally:(fun () -> ignore (Sys.command ("rm -rf " ^ tmp))) (fun () ->
      let ca_crt, rogue_ca_crt, (n1_crt, n1_key), (n2_crt, n2_key), (wl_crt, wl_key), (rn_crt, rn_key), (exp_crt, exp_key) =
        test_spiffe_and_x509 tmp
      in
      let cfg1 = assert_ok "cfg1" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:n1_crt ~key_path:n1_key ~lineage:"prod" ~self_id:1L) in
      let cfg2 = assert_ok "cfg2" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:n2_crt ~key_path:n2_key ~lineage:"prod" ~self_id:2L) in
      let cfg_wl = assert_ok "cfg_wl" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:wl_crt ~key_path:wl_key ~lineage:"staging" ~self_id:2L) in
      let cfg_rogue = assert_ok "cfg_rogue" (Raft_peer_sec.load_config ~ca_path:rogue_ca_crt ~cert_path:rn_crt ~key_path:rn_key ~lineage:"prod" ~self_id:2L) in

      (* 1. Valid mutual handshake & bidirectional encrypted framing + plaintext mode *)
      let payloads = [ (1, ""); (2, "hello raft"); (6, String.init 10000 (fun i -> Char.chr ((i * 31) land 255))) ] in
      let c_res, s_res =
        run_pair
          (fun fd ->
            let ch = assert_ok "client hs" (Raft_peer_sec.handshake_client cfg1 ~expected_peer_id:2L fd) in
            assert_eq (Raft_peer_sec.peer_node_id ch) (Some 2L) "client sees peer 2";
            List.iter (fun (tag, p) -> Raft_peer_sec.write_frame ch ~tag p) payloads;
            let reply = assert_ok "client read" (Raft_peer_sec.read_frame ch) in
            assert_eq reply (7, "server-ack-ok") "server->client payload"; Ok ())
          (fun fd ->
            let ch = assert_ok "server hs" (Raft_peer_sec.handshake_server cfg2 fd) in
            assert_eq (Raft_peer_sec.peer_node_id ch) (Some 1L) "server sees peer 1";
            List.iter (fun exp -> assert_eq (assert_ok "server read" (Raft_peer_sec.read_frame ch)) exp "c->s frame") payloads;
            Raft_peer_sec.write_frame ch ~tag:7 "server-ack-ok"; Ok ())
      in
      ignore (assert_ok "t1 c" c_res, assert_ok "t1 s" s_res);
      let p1, p2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      let ch1 = Raft_peer_sec.wrap_plain p1 and ch2 = Raft_peer_sec.wrap_plain p2 in
      assert_eq (Raft_peer_sec.peer_node_id ch1) None "plain peer_node_id";
      Raft_peer_sec.write_frame ch1 ~tag:1 "plain-ok";
      assert_eq (assert_ok "plain read" (Raft_peer_sec.read_frame ch2)) (1, "plain-ok") "plain roundtrip";
      close_q p1; close_q p2;

      (* 2. Wrong-CA cert rejected (both directions) *)
      let c2, s2 = run_pair (fun fd -> Raft_peer_sec.handshake_client cfg_rogue ~expected_peer_id:2L fd) (fun fd -> Raft_peer_sec.handshake_server cfg2 fd) in
      assert_err_contains "rogue client" "eof" c2;
      assert_err_contains "server rejects rogue client" "signature verification failed" s2;
      let cfg_rogue_srv : Raft_peer_sec.config = { cfg_rogue with ca = cfg1.ca } in
      let c2b, s2b = run_pair (fun fd -> Raft_peer_sec.handshake_client cfg1 ~expected_peer_id:2L fd) (fun fd -> Raft_peer_sec.handshake_server cfg_rogue_srv fd) in
      assert_err_contains "client rejects rogue server" "signature verification failed" c2b;
      assert_err_contains "rogue server fails" "eof" s2b;

      (* 3. Wrong-lineage SAN rejected *)
      let c3, s3 = run_pair (fun fd -> Raft_peer_sec.handshake_client cfg_wl ~expected_peer_id:2L fd) (fun fd -> Raft_peer_sec.handshake_server cfg2 fd) in
      assert_err_contains "wrong lineage client" "eof" c3;
      assert_err_contains "server rejects wrong lineage" "lineage mismatch" s3;

      (* 4. Wrong-node-ID spoofing rejected *)
      let c4, s4 = run_pair (fun fd -> Raft_peer_sec.handshake_client cfg1 ~expected_peer_id:3L fd) (fun fd -> Raft_peer_sec.handshake_server cfg2 fd) in
      assert_err_contains "client rejects node2 as node3" "node_id mismatch" c4;
      assert_err_contains "server sees abort" "eof" s4;

      (* 5. Expired cert rejected in live handshake *)
      let exp_cfg : Raft_peer_sec.config =
        { cfg1 with cert = assert_ok "exp c" (Raft_x509.parse_cert_pem (read_file exp_crt));
                    key = assert_ok "exp k" (Raft_x509.parse_privkey_pem (read_file exp_key)); self_id = 9L } in
      let c5, s5 = run_pair (fun fd -> Raft_peer_sec.handshake_client exp_cfg ~expected_peer_id:2L fd) (fun fd -> Raft_peer_sec.handshake_server cfg2 fd) in
      assert_err_contains "expired client" "eof" c5;
      assert_err_contains "server rejects expired client" "expired" s5;

      (* 6. Wire confidentiality + tampering rejected: ciphertext, MAC, header tag *)
      List.iter (fun (label, flip_pos) ->
          let _, sr = run_with_mitm cfg1 cfg2 ~expected_peer_id:2L
              ~client_fn:(fun ch -> Raft_peer_sec.write_frame ch ~tag:1 "secret-payload-123"; Ok ())
              ~server_fn:(fun ch -> Raft_peer_sec.read_frame ch)
              ~mitm_fn:(fun ~from_client ~to_server ->
                  let raw = read_raw_enc_frame from_client in
                  assert_eq (has_sub (Bytes.to_string raw) "secret-payload-123") false "wire must be encrypted";
                  let idx = if flip_pos < 0 then Bytes.length raw + flip_pos else flip_pos in
                  Bytes.set raw idx (Char.chr (Char.code (Bytes.get raw idx) lxor 0x01));
                  Raft_transport_wire.write_all to_server raw 0 (Bytes.length raw)) in
          assert_err_contains ("tamper " ^ label) "MAC mismatch" sr)
        [ ("ciphertext", 20); ("mac", -1); ("header-tag", 12) ];

      (* 7a. Replayed frame rejected by monotonic sequence check *)
      let _, sr_rep = run_with_mitm cfg1 cfg2 ~expected_peer_id:2L
          ~client_fn:(fun ch -> Raft_peer_sec.write_frame ch ~tag:1 "once"; Ok ())
          ~server_fn:(fun ch ->
              assert_eq (assert_ok "first frame" (Raft_peer_sec.read_frame ch)) (1, "once") "f0";
              Raft_peer_sec.read_frame ch)
          ~mitm_fn:(fun ~from_client ~to_server ->
              let f0 = read_raw_enc_frame from_client in
              Raft_transport_wire.write_all to_server f0 0 (Bytes.length f0);
              Raft_transport_wire.write_all to_server f0 0 (Bytes.length f0)) in
      assert_err_contains "replay rejected" "sequence mismatch" sr_rep;

      (* 7b. Reordered frames rejected by monotonic sequence check *)
      let _, sr_ord = run_with_mitm cfg1 cfg2 ~expected_peer_id:2L
          ~client_fn:(fun ch -> Raft_peer_sec.write_frame ch ~tag:1 "first"; Raft_peer_sec.write_frame ch ~tag:1 "second"; Ok ())
          ~server_fn:(fun ch -> Raft_peer_sec.read_frame ch)
          ~mitm_fn:(fun ~from_client ~to_server ->
              let f0 = read_raw_enc_frame from_client and f1 = read_raw_enc_frame from_client in
              Raft_transport_wire.write_all to_server f1 0 (Bytes.length f1);
              Raft_transport_wire.write_all to_server f0 0 (Bytes.length f0)) in
      assert_err_contains "reorder rejected" "sequence mismatch" sr_ord;

      Printf.printf "PASS: test_raft_peer_sec (all X.509, SPIFFE SAN, mTLS, tamper, replay & reorder checks passed)\n")
