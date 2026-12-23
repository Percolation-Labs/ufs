(* Tests for conditional append (expected_rev, expected_lsn), retry idempotency,
   atomic multi-key / intra-batch sequential batches, HTTP 400/409/200 wiring,
   and 3-node Raft deterministic CAS + Raft_command v1/v2 compatibility. *)

open Recollect
open Http_json

let fail msg = failwith ("FAIL: " ^ msg)
let check msg cond = if not cond then fail msg
let ok = function Ok x -> x | Error e -> fail e

let mk_tmp prefix =
  let p =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s-%d-%06x" prefix (Unix.getpid ()) (Random.int 0xffffff))
  in
  Unix.mkdir p 0o755; p

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (
      Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p);
      Unix.rmdir p)
    else Unix.unlink p

let jparse s = match Json_parser.parse s with Ok j -> j | Error e -> fail ("bad json: " ^ e)
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> fail ("missing string " ^ k)
let jint k j = match jfield k j with Some (JInt n) -> n | _ -> fail ("missing int " ^ k)
let jbool k j = match jfield k j with Some (JBool b) -> b | _ -> fail ("missing bool " ^ k)
let jarr k j = match jfield k j with Some (JArray xs) -> xs | _ -> fail ("missing array " ^ k)
let contains sub s =
  let sl = String.length s and nl = String.length sub in
  let rec go i = i + nl <= sl && (String.sub s i nl = sub || go (i + 1)) in
  go 0

let post store path body_json =
  let req : Http_server.request =
    { meth = "POST"; path; query = []; headers = []; body = json_to_string body_json }
  in
  let resp = Http_server.handle_request store req in
  (resp.status, jparse resp.body)

let ev ?expected_rev ?expected_lsn ~rid ~key payload =
  let base =
    [
      ("request_id", JString rid); ("schema", JString "cas.test@1");
      ("author", JString "tester"); ("entity_type", JString "acct");
      ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload);
    ]
  in
  let base = match expected_rev with Some r -> ("expected_rev", JInt r) :: base | None -> base in
  let base = match expected_lsn with Some l -> ("expected_lsn", JInt l) :: base | None -> base in
  JObject base

let mk_inp ?expected_rev ?expected_lsn ~rid ~key payload : Disk_store.append_input =
  {
    request_id = rid; commit_ts_ms = 1000L; valid_from_ms = 1000L; valid_to_ms = None;
    entity_type = "acct"; key; kind = Frame.Live; schema = "cas.test@1"; author = "tester";
    basis = []; refs = []; payload; expected_rev; expected_lsn;
  }

let test_single_cas_and_retry_idempotency () =
  let dir = mk_tmp "ufs-cas-single" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let store = ok (Disk_store.open_store ~dir ~stream:"cas" ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      (* Negative expected_rev / expected_lsn rejected with 400 *)
      let st_neg1, _ = post store "/v1/append" (ev ~expected_rev:(-1L) ~rid:"neg-1" ~key:"a" "v") in
      check "negative expected_rev returns 400" (st_neg1 = 400);
      let st_neg2, _ = post store "/v1/append" (ev ~expected_lsn:(-5L) ~rid:"neg-2" ~key:"a" "v") in
      check "negative expected_lsn returns 400" (st_neg2 = 400);

      (* expected_rev = 0L create-only: succeeds once, fails 409 second time *)
      let st1, j1 = post store "/v1/append" (ev ~expected_rev:0L ~rid:"r1" ~key:"a" "v1") in
      check "create-only succeeds 200" (st1 = 200 && jint "rev" j1 = 1L && jint "lsn" j1 = 1L && not (jbool "deduplicated" j1));
      let st2, j2 = post store "/v1/append" (ev ~expected_rev:0L ~rid:"r2" ~key:"a" "v2") in
      check "second create-only fails 409" (st2 = 409 && jstr "outcome" j2 = "rejected" && contains "expected_rev mismatch" (jstr "error" j2));

      (* Retry idempotency: retrying r1 with same payload returns deduplicated=true even though rev is now 1 *)
      let st1_retry, j1_retry = post store "/v1/append" (ev ~expected_rev:0L ~rid:"r1" ~key:"a" "v1") in
      check "retry of committed CAS append deduplicates" (st1_retry = 200 && jbool "deduplicated" j1_retry && jint "lsn" j1_retry = 1L && jint "rev" j1_retry = 1L);
      let st1_conflict, _ = post store "/v1/append" (ev ~expected_rev:0L ~rid:"r1" ~key:"a" "mutated") in
      check "conflicting payload retry fails 409" (st1_conflict = 409);

      (* expected_rev = 1L update succeeds; stale expected_rev = 1L fails 409 *)
      let st3, j3 = post store "/v1/append" (ev ~expected_rev:1L ~rid:"r3" ~key:"a" "v2") in
      check "update rev 1->2 succeeds" (st3 = 200 && jint "rev" j3 = 2L && jint "lsn" j3 = 2L);
      let st4, j4 = post store "/v1/append" (ev ~expected_rev:1L ~rid:"r4" ~key:"a" "v3") in
      check "stale expected_rev=1 fails 409" (st4 = 409 && contains "expected_rev mismatch" (jstr "error" j4));

      (* expected_lsn match and mismatch *)
      let st5, j5 = post store "/v1/append" (ev ~expected_lsn:2L ~rid:"r5" ~key:"b" "b1") in
      check "matching expected_lsn=2 succeeds" (st5 = 200 && jint "lsn" j5 = 3L);
      let st6, j6 = post store "/v1/append" (ev ~expected_lsn:2L ~rid:"r6" ~key:"b" "b2") in
      check "stale expected_lsn=2 fails 409" (st6 = 409 && contains "expected_lsn mismatch" (jstr "error" j6));
      check "committed_lsn remains 3" ((Disk_store.stats store).committed_lsn = 3L);
      Printf.printf "  [PASS] Single conditional append (expected_rev, expected_lsn, retry idempotency, 400/409)\n%!"))

let test_atomic_batch () =
  let dir = mk_tmp "ufs-cas-batch" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let store = ok (Disk_store.open_store ~dir ~stream:"cas" ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      (* Multi-key atomic batch succeeds with receipts *)
      let st1, j1 =
        post store "/v1/append-batch"
          (JObject
             [
               ("atomic", JBool true);
               ("events", JArray [ ev ~expected_rev:0L ~rid:"b1" ~key:"k1" "10"; ev ~expected_rev:0L ~rid:"b2" ~key:"k2" "20" ]);
             ])
      in
      check "atomic multi-key succeeds 200" (st1 = 200 && jint "committed" j1 = 2L && jint "rejected" j1 = 0L && jint "committed_lsn" j1 = 2L);
      let receipts = jarr "receipts" j1 in
      check "atomic batch returns 2 receipts" (List.length receipts = 2);
      check "receipt 0 lsn=1 rev=1" (jint "lsn" (List.nth receipts 0) = 1L && jint "rev" (List.nth receipts 0) = 1L && not (jbool "deduplicated" (List.nth receipts 0)));
      check "receipt 1 lsn=2 rev=1" (jint "lsn" (List.nth receipts 1) = 2L && jint "rev" (List.nth receipts 1) = 1L);

      (* Atomic batch where 2nd event fails expected_rev -> 0 frames committed, 1st key unchanged! *)
      let st2, j2 =
        post store "/v1/append-batch"
          (JObject
             [
               ("atomic", JBool true);
               ("events", JArray [ ev ~expected_rev:1L ~rid:"b3" ~key:"k1" "15"; ev ~expected_rev:9L ~rid:"b4" ~key:"k2" "99" ]);
             ])
      in
      check "atomic batch aborts with 409" (st2 = 409 && jstr "outcome" j2 = "rejected" && jint "committed" j2 = 0L && jint "rejected" j2 = 2L && jint "count" j2 = 2L);
      check "first event NOT committed on atomic abort" ((Disk_store.stats store).committed_lsn = 2L);
      (match Disk_store.get_key store ~entity_type:"acct" ~key:"k1" with
      | Some f -> check "k1 remains at rev 1 payload 10" (f.rev = 1L && f.payload = "10")
      | None -> fail "k1 missing");

      (* Intra-batch sequential rev update: expected_rev 0 -> 1 on same new key in one atomic batch *)
      let st3, j3 =
        post store "/v1/append-batch"
          (JObject
             [
               ("atomic", JBool true);
               ("events", JArray [ ev ~expected_rev:0L ~expected_lsn:2L ~rid:"s1" ~key:"seq" "v1"; ev ~expected_rev:1L ~expected_lsn:3L ~rid:"s2" ~key:"seq" "v2" ]);
             ])
      in
      check "intra-batch sequential CAS commits 200" (st3 = 200 && jint "committed" j3 = 2L && jint "committed_lsn" j3 = 4L);
      let s_rcpts = jarr "receipts" j3 in
      check "seq rev 1 then rev 2" (jint "rev" (List.nth s_rcpts 0) = 1L && jint "rev" (List.nth s_rcpts 1) = 2L);
      (* Full atomic batch retry deduplicates cleanly even though revs advanced *)
      let st3_retry, j3_retry =
        post store "/v1/append-batch"
          (JObject
             [
               ("atomic", JBool true);
               ("events", JArray [ ev ~expected_rev:0L ~expected_lsn:2L ~rid:"s1" ~key:"seq" "v1"; ev ~expected_rev:1L ~expected_lsn:3L ~rid:"s2" ~key:"seq" "v2" ]);
             ])
      in
      check "atomic batch retry deduplicates" (st3_retry = 200 && jint "deduplicated" j3_retry = 2L && jint "committed_lsn" j3_retry = 4L);
      Printf.printf "  [PASS] Atomic batch (multi-key, all-or-nothing abort, intra-batch sequential rev/lsn, retry dedup)\n%!"))

let test_raft_deterministic_cas () =
  let dirs = Array.init 3 (fun i -> mk_tmp (Printf.sprintf "ufs-cas-raft-%d" i)) in
  Fun.protect ~finally:(fun () -> Array.iter rm_rf dirs) (fun () ->
    let lin = "raft-cas-lineage-01" in
    let stores =
      Array.map (fun d -> ok (Disk_store.open_store ~dir:d ~stream:"cas" ~lineage:lin ())) dirs
    in
    Fun.protect ~finally:(fun () -> Array.iter Disk_store.close stores) (fun () ->
      (* Verify Raft_command v2 round-trip preserves atomic + expected_rev + expected_lsn *)
      let batch_ok =
        [
          mk_inp ~expected_rev:0L ~expected_lsn:0L ~rid:"rc-1" ~key:"x" "a";
          mk_inp ~expected_rev:1L ~expected_lsn:1L ~rid:"rc-2" ~key:"x" "b";
        ]
      in
      let enc_ok = ok (Raft_command.encode_batch ~atomic:true batch_ok) in
      check "v2 magic header" (String.sub enc_ok 0 6 = "RCLC\000\002");
      let dec_atomic, dec_ok = ok (Raft_command.decode_batch_full enc_ok) in
      check "v2 round-trip preserves atomic and CAS fields" (dec_atomic && dec_ok = batch_ok);

      (* Verify backward-compatible decode of v1 "RCLC\000\001" frame *)
      let b_v1 = Buffer.create 64 in
      Buffer.add_string b_v1 "RCLC\000\001";
      let put32 n = let t = Bytes.create 4 in Bytes.set_int32_be t 0 (Int32.of_int n); Buffer.add_bytes b_v1 t in
      let put64 n = let t = Bytes.create 8 in Bytes.set_int64_be t 0 n; Buffer.add_bytes b_v1 t in
      let puts s = put32 (String.length s); Buffer.add_string b_v1 s in
      put32 1; puts "v1-r1"; put64 10L; put64 10L; Buffer.add_uint8 b_v1 0;
      puts "acct"; puts "legacy"; Buffer.add_uint8 b_v1 0; puts "cas@1"; puts "tester";
      put32 0; put32 0; puts "old";
      let v1_atomic, v1_items = ok (Raft_command.decode_batch_full (Buffer.contents b_v1)) in
      check "v1 backward-compat decode" ((not v1_atomic) && List.length v1_items = 1 && (List.hd v1_items).expected_rev = None && (List.hd v1_items).expected_lsn = None);

      (* Apply batch_ok (succeeds) and batch_abort (fails CAS on 2nd item) across all 3 replicas *)
      let batch_abort =
        [
          mk_inp ~expected_rev:2L ~rid:"rc-3" ~key:"x" "c";
          mk_inp ~expected_rev:99L ~rid:"rc-4" ~key:"y" "bad";
        ]
      in
      let enc_abort = ok (Raft_command.encode_batch ~atomic:true batch_abort) in
      let apply_cmd s idx term raw =
        let atomic, xs = ok (Raft_command.decode_batch_full raw) in
        Disk_store.apply_raft_batch s ~atomic ~raft_index:idx ~raft_term:term xs
      in
      let outs1 = Array.map (fun s -> apply_cmd s 1L 1L enc_ok) stores in
      let outs2 = Array.map (fun s -> apply_cmd s 2L 1L enc_abort) stores in
      Array.iteri (fun i o ->
        match o with
        | [ Disk_store.Committed r1; Disk_store.Committed r2 ] ->
            check (Printf.sprintf "replica %d committed batch_ok" i) (r1.lsn = 1L && r2.lsn = 2L && r2.rev = 2L)
        | _ -> fail "expected 2 committed on replica") outs1;
      Array.iteri (fun i o ->
        match o with
        | [ Disk_store.Rejected m1; Disk_store.Rejected m2 ] ->
            check (Printf.sprintf "replica %d aborted batch_abort" i) (m1 = m2 && contains "expected_rev mismatch" m1)
        | _ -> fail "expected 2 rejected on replica") outs2;
      let v0 = ok (Disk_store.verify_disk stores.(0)) in
      for i = 0 to 2 do
        check "all 3 replicas have cursor (2,1)" (Disk_store.applied_raft_cursor stores.(i) = (2L, 1L));
        check "all 3 replicas have committed_lsn 2" ((Disk_store.stats stores.(i)).committed_lsn = 2L);
        check "all 3 replicas match disk digest" (ok (Disk_store.verify_disk stores.(i)) = v0)
      done;
      Printf.printf "  [PASS] 3-node Raft deterministic CAS + Raft_command v1/v2 round-trip\n%!"))

let test_pin_latest_refs () =
  let dir = mk_tmp "recollect-pin-" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let store = ok (Disk_store.open_store ~dir ~stream:"cas.pin" ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let post path body =
        Http_server.handle_request store { meth = "POST"; path; query = []; headers = []; body }
      in
      let r_batch =
        post "/v1/append-batch"
          {|{"atomic":true,"events":[
             {"schema":"svc@1","author":"ops","entity_type":"service","key":"billing","payload":{"tier":1}},
             {"schema":"pol@1","author":"ops","entity_type":"policy","key":"sla","payload":{"ms":50},
              "refs":[{"edge_kind":"governs","target_type":"service","target_key":"billing","pin_latest":true}]}
           ]}|}
      in
      check "intra-batch pin_latest succeeds" (r_batch.status = 200);
      let pol = Option.get (Disk_store.get_key store ~entity_type:"policy" ~key:"sla") in
      check "intra-batch pinned to rev 1" (List.exists (fun (r : Frame.ref_edge) -> r.target_key = "billing" && r.target_rev = Some 1L) pol.refs);
      ignore (post "/v1/append" {|{"schema":"svc@1","author":"ops","entity_type":"service","key":"billing","payload":{"tier":2}}|});
      let r_single =
        post "/v1/append"
          {|{"schema":"runbook@1","author":"ops","entity_type":"runbook","key":"rb1","payload":{"step":"check"},
             "refs":[{"edge_kind":"covers","target_type":"service","target_key":"billing","pin_latest":true}]}|}
      in
      check "single pin_latest succeeds" (r_single.status = 200);
      let rb = Option.get (Disk_store.get_key store ~entity_type:"runbook" ~key:"rb1") in
      check "single pinned to latest rev 2" (List.exists (fun (r : Frame.ref_edge) -> r.target_key = "billing" && r.target_rev = Some 2L) rb.refs);
      let r_missing =
        post "/v1/append"
          {|{"schema":"runbook@1","author":"ops","entity_type":"runbook","key":"rb2","payload":{},
             "refs":[{"edge_kind":"covers","target_type":"service","target_key":"ghost","pin_latest":true}]}|}
      in
      check "missing pin_latest target rejected 400" (r_missing.status = 400 && contains "not found" r_missing.body);
      let r_both =
        post "/v1/append"
          {|{"schema":"runbook@1","author":"ops","entity_type":"runbook","key":"rb3","payload":{},
             "refs":[{"edge_kind":"covers","target_type":"service","target_key":"billing","target_rev":1,"pin_latest":true}]}|}
      in
      check "target_rev + pin_latest rejected 400" (r_both.status = 400);
      Printf.printf "  [PASS] JSON pin_latest refs (single, intra-batch, missing-target & conflict validation)\n%!"))

let () =
  Random.self_init ();
  Printf.printf "=== Conditional Append & Atomic Batch Suite ===\n%!";
  test_single_cas_and_retry_idempotency ();
  test_atomic_batch ();
  test_raft_deterministic_cas ();
  test_pin_latest_refs ();
  Printf.printf "ALL CONDITIONAL APPEND TESTS PASSED.\n%!"
