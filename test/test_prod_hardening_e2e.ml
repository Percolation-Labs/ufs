(* End-to-end live integration tests for production hardening:
   1. Live 3-node Raft cluster running mutual X.509 SPIFFE-SAN mTLS on :7520
      (including encrypted follower-to-leader forwarding & 3/3 BLAKE2B parity).
   2. Live HTTP OIDC/JWKS RS256 + live revocation + author-to-sub enforcement.
   3. Live recollect_export --backup-drill --restore-to CLI + HTTP 410 Gone
      retention coverage boundary on /v1/reconstruct and /v1/entity. *)

open Recollect

let ok label = function Ok x -> x | Error e -> failwith (label ^ ": " ^ e)
let assert_eq label a b = if a <> b then failwith ("assertion failed: " ^ label)

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let with_temp_dir prefix f =
  let d = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir d 0o755;
  Fun.protect ~finally:(fun () -> try rm_rf d with _ -> ()) (fun () -> f d)

let run_sh cmd =
  if Sys.command cmd <> 0 then failwith ("command failed: " ^ cmd)

let write_file path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)
let read_file path = In_channel.with_open_bin path In_channel.input_all

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      Unix.setsockopt fd Unix.SO_REUSEADDR true;
      Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port")

let gen_cluster_certs dir lineage =
  let ca_key = Filename.concat dir "ca.key" and ca_crt = Filename.concat dir "ca.crt" in
  let ca_cfg = Filename.concat dir "ca.cnf" in
  write_file ca_cfg
    "[req]\ndistinguished_name=dn\nx509_extensions=v3_ca\nprompt=no\n[dn]\nCN=recollect-ca\n\
     [v3_ca]\nbasicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\n";
  run_sh (Printf.sprintf "openssl req -x509 -newkey rsa:2048 -nodes -keyout %s -out %s -days 5 -sha256 -config %s 2>/dev/null"
            (Filename.quote ca_key) (Filename.quote ca_crt) (Filename.quote ca_cfg));
  let mk_node id =
    let key = Filename.concat dir (Printf.sprintf "n%Ld.key" id) in
    let csr = Filename.concat dir (Printf.sprintf "n%Ld.csr" id) in
    let crt = Filename.concat dir (Printf.sprintf "n%Ld.crt" id) in
    let ext = Filename.concat dir (Printf.sprintf "n%Ld.ext" id) in
    write_file ext (Printf.sprintf "basicConstraints=CA:FALSE\nsubjectAltName=URI:%s\n"
                      (Raft_x509.spiffe_uri ~lineage ~node_id:id));
    run_sh (Printf.sprintf "openssl req -newkey rsa:2048 -nodes -keyout %s -out %s -subj '/CN=node-%Ld' 2>/dev/null"
              (Filename.quote key) (Filename.quote csr) id);
    run_sh (Printf.sprintf "openssl x509 -req -in %s -CA %s -CAkey %s -CAcreateserial -out %s -days 5 -sha256 -extfile %s 2>/dev/null"
              (Filename.quote csr) (Filename.quote ca_crt) (Filename.quote ca_key) (Filename.quote crt) (Filename.quote ext));
    (crt, key)
  in
  (ca_crt, mk_node 1L, mk_node 2L, mk_node 3L)

let test_live_mtls_raft_cluster () =
  with_temp_dir "ufs_mtls_raft" (fun dir ->
      let lineage = "prod-mtls-lin" and stream = "prod.events" in
      let ca_crt, (c1, k1), (c2, k2), (c3, k3) = gen_cluster_certs dir lineage in
      let p1 = free_port () and p2 = free_port () and p3 = free_port () in
      let peers : Raft_transport.peer list =
        [ { id = 1L; host = "127.0.0.1"; port = p1 };
          { id = 2L; host = "127.0.0.1"; port = p2 };
          { id = 3L; host = "127.0.0.1"; port = p3 } ]
      in
      let start_node id port crt key =
        let ndir = Filename.concat dir (Printf.sprintf "node-%Ld" id) in
        Unix.mkdir ndir 0o755;
        let peer_sec = ok "load_config" (Raft_peer_sec.load_config ~ca_path:ca_crt ~cert_path:crt ~key_path:key ~lineage ~self_id:id) in
        ok "raft start" (Raft_node.start ~node_id:id ~lineage ~stream ~dir:ndir ~host:"127.0.0.1"
                           ~raft_port:port ~peers ~peer_sec ~tick_ms:40 ~election_ticks:8 ~heartbeat_ticks:2 ())
      in
      let n1 = start_node 1L p1 c1 k1 and n2 = start_node 2L p2 c2 k2 and n3 = start_node 3L p3 c3 k3 in
      Fun.protect ~finally:(fun () -> Raft_node.stop n1; Raft_node.stop n2; Raft_node.stop n3) (fun () ->
          let rec wait_leader n =
            if n <= 0 then failwith "mTLS 3-node cluster did not elect a leader";
            match ((Raft_node.full_status n1).leader, (Raft_node.full_status n2).leader, (Raft_node.full_status n3).leader) with
            | Some l1, Some l2, Some l3 when l1 = l2 && l2 = l3 -> l1
            | _ -> Thread.delay 0.05; wait_leader (n - 1)
          in
          let leader_id = wait_leader 120 in
          (* Write through a FOLLOWER to prove encrypted follower-to-leader forwarding works! *)
          let follower = if leader_id = 1L then n2 else n1 in
          for i = 1 to 10 do
            let inp : Disk_store.append_input =
              { request_id = Printf.sprintf "mtls-req-%d" i; commit_ts_ms = Int64.of_int (1000 + i);
                valid_from_ms = Int64.of_int (1000 + i); valid_to_ms = None; entity_type = "order";
                key = Printf.sprintf "o-%d" i; kind = Frame.Live; schema = "order@1"; author = "svc:mtls";
                basis = []; refs = []; payload = Printf.sprintf "{\"i\":%d}" i; expected_rev = None; expected_lsn = None }
            in
            match Raft_node.append follower inp with
            | Disk_store.Committed _ -> ()
            | Disk_store.Rejected e -> failwith ("mTLS append rejected: " ^ e)
            | Disk_store.Unresolved { reason; _ } -> failwith ("mTLS append unresolved: " ^ reason)
          done;
          (* Verify all 3 nodes reach identical BLAKE2B-256 digest *)
          let rec wait_parity n =
            if n <= 0 then failwith "mTLS 3-node parity timeout";
            match (Raft_node.verify n1, Raft_node.verify n2, Raft_node.verify n3) with
            | Ok (10, 10L, h1), Ok (10, 10L, h2), Ok (10, 10L, h3) when h1 = h2 && h2 = h3 -> ()
            | _ -> Thread.delay 0.05; wait_parity (n - 1)
          in
          wait_parity 80;
          (* Rogue plaintext client trying to send raw Raft RPC to encrypted :7520 must be dropped *)
          let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
          Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
              Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, p1));
              Raft_transport_wire.write_frame fd ~tag:Raft_transport_wire.tag_snap_manifest_req "";
              match Raft_transport_wire.read_frame fd with
              | Ok _ -> failwith "plaintext client must not succeed against mTLS peer port"
              | Error _ -> ())));
  Printf.printf "  [PASS] Live 3-node mTLS Raft cluster: encrypted election, follower forwarding, 3/3 BLAKE2B parity & plaintext rejection\n%!"

let test_http_oidc_author_binding_and_revocation () =
  with_temp_dir "ufs_http_oidc" (fun dir ->
      let key_p = Filename.concat dir "idp.key" in
      run_sh (Printf.sprintf "openssl genpkey -algorithm RSA -pkeyopt rsa_keygen_bits:2048 -out %s 2>/dev/null" (Filename.quote key_p));
      let n, e, d = ok "extract rsa" (Grant_jwks.extract_rsa_key_from_pem (read_file key_p)) in
      let jwks_p = Filename.concat dir "jwks.json" and rev_p = Filename.concat dir "rev.json" in
      write_file jwks_p (Printf.sprintf {|{"keys":[{"kty":"RSA","kid":"k1","use":"sig","alg":"RS256","n":"%s","e":"%s"}]}|}
                           (Grant_jwt.base64url_encode n) (Grant_jwt.base64url_encode e));
      write_file rev_p {|{"revoked_subjects":[],"revoked_jtis":[],"not_before_by_subject":{}}|};
      let auth = ok "oidc cfg" (Grant_auth.oidc_jwks_config ~jwks_source:(Grant_jwks.File jwks_p)
                                  ~revocation_source:(Grant_jwks.File rev_p) ~refresh_s:0.05
                                  ~issuer:"https://idp.test" ~audience:"recollect" ~bind_author:true ()) in
      let tok = ok "sign" (Grant_jwks.sign_rs256_for_test ~kid:(Some "k1") ~n ~d ~issuer:"https://idp.test"
                             ~audience:"recollect" ~subject:"agent:alice" ~scopes:[ "recollect:write"; "recollect:read" ]
                             ~jti:"jti-1" ~ttl_s:300 ()) in
      let sdir = Filename.concat dir "store" in Unix.mkdir sdir 0o755;
      let store = ok "open" (Disk_store.open_store ~dir:sdir ~stream:"s" ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
          let post_ev author req_id =
            let body = Printf.sprintf {|{"request_id":"%s","entity_type":"doc","key":"k1","schema":"v1","author":"%s","payload":"{}"}|} req_id author in
            Http_server.handle_request ~auth store
              { meth = "POST"; path = "/v1/append"; query = []; headers = [ ("Authorization", "Bearer " ^ tok) ]; body }
          in
          assert_eq "matching author -> 200" 200 (post_ev "agent:alice" "r1").status;
          assert_eq "spoofed author -> 403" 403 (post_ev "agent:bob" "r2").status;
          (* Revoke agent:alice live and wait for short refresh TTL *)
          write_file rev_p {|{"revoked_subjects":["agent:alice"],"revoked_jtis":[],"not_before_by_subject":{}}|};
          Thread.delay 0.08;
          assert_eq "revoked subject -> 401" 401 (post_ev "agent:alice" "r3").status));
  Printf.printf "  [PASS] Live HTTP oidc-jwks + --auth-bind-author (403 spoof reject) + live revocation (401)\n%!"

let test_cli_backup_drill_and_http_retention_410 () =
  with_temp_dir "ufs_cli_drill" (fun dir ->
      let sdir = Filename.concat dir "store" and bdir = Filename.concat dir "backup" and rdir = Filename.concat dir "restored" in
      Unix.mkdir sdir 0o755;
      let store = ok "open" (Disk_store.open_store ~dir:sdir ~stream:"s" ~max_segment_bytes:4096 ()) in
      let pad = String.make 240 'z' in
      for i = 1 to 60 do
        let inp : Disk_store.append_input =
          { request_id = Printf.sprintf "b-%d" i; commit_ts_ms = Int64.of_int (1000 + i);
            valid_from_ms = Int64.of_int (1000 + i); valid_to_ms = None; entity_type = "doc";
            key = Printf.sprintf "k-%d" (i mod 15); kind = Frame.Live; schema = "v1"; author = "cli";
            basis = []; refs = []; payload = Printf.sprintf "{\"i\":%d,\"p\":\"%s\"}" i pad; expected_rev = None; expected_lsn = None }
        in
        match Disk_store.append store inp with Disk_store.Committed _ -> () | _ -> failwith "append"
      done;
      ignore (ok "ckpt" (Checkpoint.save ~dir:sdir store));
      Disk_store.close store;
      run_sh (Printf.sprintf "../bin/recollect_export.exe --dir %s --output %s --backup-drill --restore-to %s --retention-max-segments 1 >/dev/null"
                (Filename.quote sdir) (Filename.quote bdir) (Filename.quote rdir));
      (* Record retention floor and verify HTTP /v1/reconstruct & /v1/entity return 410 Gone below floor *)
      let store2 = ok "reopen" (Disk_store.open_store ~dir:sdir ~stream:"s" ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close store2) (fun () ->
          let plan = ok "plan" (Retention.plan_gc ~dir:sdir store2 ~policy:{ max_segments = Some 1; max_bytes = None; min_keep_lsn = 60L } ~verified_backup_lsn:60L ()) in
          ignore (ok "record" (Retention.record_pruned ~dir:sdir plan ~verified_backup_lsn:60L ~checkpoint_lsn:60L));
          let r_old = Http_server.handle_request store2 { meth = "GET"; path = "/v1/reconstruct"; query = [ ("known_at", "1") ]; headers = []; body = "" } in
          assert_eq "reconstruct below retention floor -> 410" 410 r_old.status;
          let e_old = Http_server.handle_request store2 { meth = "GET"; path = "/v1/entity"; query = [ ("type", "doc"); ("key", "k-1"); ("known_at", "1") ]; headers = []; body = "" } in
          assert_eq "entity below retention floor -> 410" 410 e_old.status;
          let r_ok = Http_server.handle_request store2 { meth = "GET"; path = "/v1/reconstruct"; query = [ ("known_at", "60") ]; headers = []; body = "" } in
          assert_eq "reconstruct at head -> 200" 200 r_ok.status));
  Printf.printf "  [PASS] Live recollect_export --backup-drill --restore-to CLI + HTTP 410 Gone retention boundary\n%!"

let () =
  Printf.printf "=== UFS Production Hardening E2E Suite ===\n%!";
  test_live_mtls_raft_cluster ();
  test_http_oidc_author_binding_and_revocation ();
  test_cli_backup_drill_and_http_retention_410 ();
  Printf.printf "ALL PRODUCTION HARDENING E2E TESTS PASSED.\n%!"
