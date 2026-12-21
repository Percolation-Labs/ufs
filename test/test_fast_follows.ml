open Recollect

let check cond msg =
  if not cond then failwith ("ASSERTION FAILED: " ^ msg)

let must_ok msg = function
  | Ok v -> v
  | Error e -> failwith (Printf.sprintf "UNEXPECTED ERROR (%s): %s" msg e)

let must_disk_commit msg = function
  | Disk_store.Committed r -> r
  | Disk_store.Rejected reason ->
      failwith (Printf.sprintf "UNEXPECTED DISK REJECTION (%s): %s" msg reason)
  | Disk_store.Unresolved { request_id; reason } ->
      failwith
        (Printf.sprintf "UNEXPECTED DISK UNRESOLVED (%s, req=%s): %s" msg
           request_id reason)

let contains_substring ~needle haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let rec rm_rf path =
  try
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
        let dh = Unix.opendir path in
        Fun.protect
          ~finally:(fun () -> try Unix.closedir dh with Unix.Unix_error _ -> ())
          (fun () ->
            let rec loop () =
              match Unix.readdir dh with
              | "." | ".." -> loop ()
              | entry ->
                  rm_rf (Filename.concat path entry);
                  loop ()
              | exception End_of_file -> ()
            in
            loop ());
        Unix.rmdir path
    | _ -> Unix.unlink path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let pid = Unix.getpid () in
  let rec attempt i =
    let dir =
      Filename.concat base
        (Printf.sprintf "%s_%d_%d_%d" prefix pid
           (int_of_float (Unix.gettimeofday () *. 1000.0) land 0xFFFFF)
           i)
    in
    try
      Unix.mkdir dir 0o755;
      dir
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (i + 1)
  in
  attempt 0

let append_live store ~req ~ts ~valid_from ?valid_to ~entity_type ~key
    ?(refs = []) payload =
  must_disk_commit req
    (Disk_store.append store
       {
         Disk_store.request_id = req;
         commit_ts_ms = ts;
         valid_from_ms = valid_from;
         valid_to_ms = valid_to;
         entity_type;
         key;
         kind = Frame.Live;
         schema = "test.record@1";
         author = "test";
         basis = [];
         refs;
         payload;
       })

let append_tombstone store ~req ~ts ~valid_from ~entity_type ~key =
  must_disk_commit req
    (Disk_store.append store
       {
         Disk_store.request_id = req;
         commit_ts_ms = ts;
         valid_from_ms = valid_from;
         valid_to_ms = None;
         entity_type;
         key;
         kind = Frame.Tombstone;
         schema = "test.record@1";
         author = "test";
         basis = [];
         refs = [];
         payload = "";
       })

let append_retract store ~req ~ts ~valid_from ~entity_type ~key ~target_lsn =
  must_disk_commit req
    (Disk_store.append store
       {
         Disk_store.request_id = req;
         commit_ts_ms = ts;
         valid_from_ms = valid_from;
         valid_to_ms = None;
         entity_type;
         key;
         kind = Frame.Retract target_lsn;
         schema = "test.record@1";
         author = "test";
         basis = [];
         refs = [];
         payload = "";
       })

let frame_triples frames =
  List.map (fun (f : Frame.t) -> (f.entity_type, f.key, f.rev)) frames

(* ------------------------------------------------------------------------- *)
(* 1. Secondary_index: JSON & k=v extraction, updates, tombstones, rebuild   *)
(* ------------------------------------------------------------------------- *)

let test_secondary_index () =
  let dir = make_temp_dir "recollect_sec_idx" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      check
        (Secondary_index.default_fields
         = [ "status"; "verdict"; "op"; "owner"; "priority" ])
        "default_fields must match contract";
      let idx = Secondary_index.create () in
      check
        (Secondary_index.indexed_fields idx = Secondary_index.default_fields)
        "indexed_fields must default to default_fields";

      let store =
        must_ok "open store" (Disk_store.open_store ~dir ~stream:"sec.s1" ())
      in
      let index_latest entity_type key =
        match Disk_store.get_key store ~entity_type ~key with
        | Some f -> Secondary_index.index_frame idx f
        | None -> failwith ("expected committed frame for " ^ entity_type ^ ":" ^ key)
      in

      (* JSON payload with string, escaped quotes, int, bool, nested object, array, null *)
      ignore
        (append_live store ~req:"s-1" ~ts:100L ~valid_from:100L
           ~entity_type:"task" ~key:"t-03"
           {|{"status": "open", "priority": 1, "verdict": true, "owner": "alice \"lead\"", "nested": {"status": "nested-ghost"}, "tags": ["open"], "op": null}|});
      index_latest "task" "t-03";

      (* Semicolon-delimited k=v;k2=v2 payloads *)
      ignore
        (append_live store ~req:"s-2" ~ts:110L ~valid_from:110L
           ~entity_type:"task" ~key:"t-01"
           "status=open; owner=bob ; priority=2; op=deploy");
      index_latest "task" "t-01";

      ignore
        (append_live store ~req:"s-3" ~ts:120L ~valid_from:120L
           ~entity_type:"decision" ~key:"d-01"
           {|{"status":"open","verdict":"approved","owner":"carol","priority":1}|});
      index_latest "decision" "d-01";

      ignore
        (append_live store ~req:"s-4" ~ts:130L ~valid_from:130L
           ~entity_type:"task" ~key:"t-02"
           "status=open;owner=bob;priority=3");
      index_latest "task" "t-02";

      (* Opaque / non-KV payload must not error or pollute index *)
      ignore
        (append_live store ~req:"s-5" ~ts:140L ~valid_from:140L
           ~entity_type:"sensor" ~key:"raw-1" "42C\000opaque");
      index_latest "sensor" "raw-1";

      (* Verify JSON extraction *)
      check
        (frame_triples
           (Secondary_index.query ~field:"owner" ~value:{|alice "lead"|} idx)
         = [ ("task", "t-03", 1L) ])
        "JSON escaped string owner must match";
      check
        (frame_triples
           (Secondary_index.query ~field:"verdict" ~value:"true" idx)
         = [ ("task", "t-03", 1L) ])
        "JSON bool verdict=true must match";
      check
        (Secondary_index.query ~field:"status" ~value:"nested-ghost" idx = [])
        "nested JSON field must not leak into top-level index";
      check
        (frame_triples (Secondary_index.query ~field:"priority" ~value:"1" idx)
         = [ ("decision", "d-01", 1L); ("task", "t-03", 1L) ])
        "JSON int priority=1 must match and sort by (entity_type, key)";

      (* Verify k=v extraction, entity_type filter, sorting, and limit *)
      check
        (frame_triples (Secondary_index.query ~field:"status" ~value:"open" idx)
         = [
             ("decision", "d-01", 1L);
             ("task", "t-01", 1L);
             ("task", "t-02", 1L);
             ("task", "t-03", 1L);
           ])
        "query must return all matching live frames sorted by (entity_type, key)";
      check
        (frame_triples
           (Secondary_index.query ~entity_type:"task" ~field:"status"
              ~value:"open" idx)
         = [ ("task", "t-01", 1L); ("task", "t-02", 1L); ("task", "t-03", 1L) ])
        "entity_type filter must restrict matches to task";
      check
        (frame_triples
           (Secondary_index.query ~entity_type:"task" ~field:"status"
              ~value:"open" ~limit:2 idx)
         = [ ("task", "t-01", 1L); ("task", "t-02", 1L) ])
        "limit must cap sorted results deterministically";
      check
        (Secondary_index.query ~field:"status" ~value:"open" ~limit:0 idx = [])
        "limit:0 must return empty list";
      check
        (frame_triples (Secondary_index.query ~field:"op" ~value:"deploy" idx)
         = [ ("task", "t-01", 1L) ])
        "k=v op=deploy must match";

      (* Live update: status=open -> status=closed must cleanly remove stale entries *)
      ignore
        (append_live store ~req:"s-6" ~ts:150L ~valid_from:150L
           ~entity_type:"task" ~key:"t-01"
           {|{"status":"closed","priority":2}|});
      index_latest "task" "t-01";
      check
        (frame_triples
           (Secondary_index.query ~entity_type:"task" ~field:"status"
              ~value:"open" idx)
         = [ ("task", "t-02", 1L); ("task", "t-03", 1L) ])
        "stale status=open entry must be removed on live update";
      check
        (frame_triples
           (Secondary_index.query ~field:"status" ~value:"closed" idx)
         = [ ("task", "t-01", 2L) ])
        "updated status=closed must return latest revision";
      check
        (Secondary_index.query ~field:"op" ~value:"deploy" idx = [])
        "dropped field op=deploy must not leave ghost match after update";

      (* Tombstone removal *)
      ignore
        (append_tombstone store ~req:"s-7" ~ts:160L ~valid_from:160L
           ~entity_type:"task" ~key:"t-02");
      index_latest "task" "t-02";
      check
        (frame_triples
           (Secondary_index.query ~entity_type:"task" ~field:"status"
              ~value:"open" idx)
         = [ ("task", "t-03", 1L) ])
        "tombstoned entity must disappear from status index";
      check
        (Secondary_index.query ~field:"owner" ~value:"bob" idx = [])
        "tombstoned entity must disappear from owner index";

      (* Stats sanity check *)
      let st = Secondary_index.stats idx in
      check (List.assoc "status" st = 3)
        "3 live entities have status (d-01, t-01, t-03)";
      check (List.assoc "owner" st = 2)
        "2 live entities have owner (d-01, t-03)";
      check (List.assoc "op" st = 0) "0 live entities have op";

      (* Restart parity: close store, reopen from disk, rebuild index *)
      Disk_store.close store;
      let store2 =
        must_ok "reopen store" (Disk_store.open_store ~dir ~stream:"sec.s1" ())
      in
      Fun.protect
        ~finally:(fun () -> Disk_store.close store2)
        (fun () ->
          let rebuilt =
            Secondary_index.rebuild (Disk_store.committed_frames store2)
          in
          check
            (Secondary_index.indexed_fields rebuilt
             = Secondary_index.indexed_fields idx)
            "rebuild indexed_fields parity";
          check
            (Secondary_index.stats rebuilt = Secondary_index.stats idx)
            "rebuild stats parity after restart";
          List.iter
            (fun (field, value) ->
              let live_q =
                frame_triples (Secondary_index.query ~field ~value idx)
              in
              let reb_q =
                frame_triples (Secondary_index.query ~field ~value rebuilt)
              in
              check (live_q = reb_q)
                (Printf.sprintf "rebuild query parity for %s=%s" field value))
            [
              ("status", "open");
              ("status", "closed");
              ("priority", "1");
              ("priority", "2");
              ("owner", "carol");
              ("owner", "bob");
              ("op", "deploy");
              ("entity_type", "task");
              ("kind", "live");
            ]);

      Printf.printf "  [PASS] Secondary_index JSON/k=v extraction, updates, tombstones & rebuild parity\n")

(* ------------------------------------------------------------------------- *)
(* 2. Checkpoint: save/list/load_latest, fast-path fold, retract fallback,   *)
(*    Limited coverage honesty, and NDJSON export                            *)
(* ------------------------------------------------------------------------- *)

let test_checkpoint_and_retention () =
  let dir = make_temp_dir "recollect_ckpt" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let stream = "ckpt.s1" in
      let store = must_ok "open store" (Disk_store.open_store ~dir ~stream ()) in
      Fun.protect
        ~finally:(fun () -> Disk_store.close store)
        (fun () ->
          let r1 =
            append_live store ~req:"c-1" ~ts:100L ~valid_from:100L
              ~entity_type:"acct" ~key:"a1" {|{"status":"open","owner":"ada"}|}
          in
          let r2 =
            append_live store ~req:"c-2" ~ts:200L ~valid_from:200L
              ~entity_type:"acct" ~key:"a2" {|{"status":"open","owner":"ben"}|}
          in
          ignore r1;
          ignore r2;

          let valid_at = 5000L in
          let ckpt =
            must_ok "checkpoint save"
              (Checkpoint.save ~dir ~valid_at store)
          in
          let st = Disk_store.stats store in
          check (ckpt.lineage = st.lineage) "checkpoint lineage must match store";
          check (ckpt.stream = stream) "checkpoint stream must match store";
          check (ckpt.cursor_lsn = st.committed_lsn)
            "checkpoint cursor_lsn must match committed_lsn";

          (* list & load_latest *)
          let listed = Checkpoint.list ~dir in
          check (List.length listed = 1) "Checkpoint.list must return 1 checkpoint";
          (match
             Checkpoint.load_latest ~dir ~lineage:st.lineage ~stream
               ~projector_version:ckpt.projector_version
               ~max_lsn:st.committed_lsn ~valid_at:(Some valid_at)
               ~retraction_policy:Reconstruct.Reappear_earlier
           with
          | Some loaded ->
              check (loaded.canonical_hash = ckpt.canonical_hash)
                "load_latest canonical_hash must match saved checkpoint"
          | None -> failwith "load_latest must find saved checkpoint");
          check
            (Checkpoint.load_latest ~dir ~lineage:"wrong-lineage" ~stream
               ~projector_version:ckpt.projector_version
               ~max_lsn:st.committed_lsn ~valid_at:(Some valid_at)
               ~retraction_policy:Reconstruct.Reappear_earlier
             = None)
            "load_latest must not match a different lineage";

          (* export_ndjson *)
          let snap_base =
            Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream)
              ~known_at:st.committed_lsn ~valid_at
              (Disk_store.committed_frames store)
          in
          let ndjson = Checkpoint.export_ndjson snap_base in
          let lines =
            String.split_on_char '\n' ndjson
            |> List.filter (fun l -> String.trim l <> "")
          in
          check (List.length lines = List.length ckpt.rows)
            "export_ndjson must emit one JSON line per checkpoint row";
          check (contains_substring ~needle:"\"a1\"" ndjson)
            "export_ndjson must contain key a1";
          check (contains_substring ~needle:"\"a2\"" ndjson)
            "export_ndjson must contain key a2";

          (* Post-checkpoint appends -> fast-path reconstruct_with_checkpoint *)
          ignore
            (append_live store ~req:"c-3" ~ts:300L ~valid_from:300L
               ~entity_type:"acct" ~key:"a1"
               {|{"status":"closed","owner":"ada"}|});
          ignore
            (append_live store ~req:"c-4" ~ts:400L ~valid_from:400L
               ~entity_type:"acct" ~key:"a3"
               {|{"status":"open","owner":"cara"}|});

          let st_post = Disk_store.stats store in
          let snap_ckpt, cov_ckpt, used_ckpt =
            Checkpoint.reconstruct_with_checkpoint ~dir
              ~known_at:st_post.committed_lsn ~valid_at store
          in
          let snap_full =
            Reconstruct.reconstruct_at_time ~scope:(st_post.lineage, st_post.stream)
              ~known_at:st_post.committed_lsn ~valid_at
              (Disk_store.committed_frames store)
          in
          check used_ckpt
            "reconstruct_with_checkpoint must use checkpoint when eligible";
          check (cov_ckpt = Checkpoint.Complete)
            "coverage must be Complete without retention gaps";
          check (snap_ckpt.canonical_hash = snap_full.canonical_hash)
            "checkpoint-accelerated canonical_hash must match full fold exactly";

          (* Post-checkpoint Retract targeting pre-checkpoint LSN -> safe fallback *)
          ignore
            (append_retract store ~req:"c-5" ~ts:500L ~valid_from:500L
               ~entity_type:"acct" ~key:"a2" ~target_lsn:r2.lsn);
          let st_ret = Disk_store.stats store in
          let snap_ret, cov_ret, used_ret =
            Checkpoint.reconstruct_with_checkpoint ~dir
              ~known_at:st_ret.committed_lsn ~valid_at store
          in
          let snap_ret_full =
            Reconstruct.reconstruct_at_time ~scope:(st_ret.lineage, st_ret.stream)
              ~known_at:st_ret.committed_lsn ~valid_at
              (Disk_store.committed_frames store)
          in
          check (not used_ret)
            "post-checkpoint Retract targeting pre-checkpoint LSN must fall back to full fold";
          check (cov_ret = Checkpoint.Complete)
            "retract fallback without retention loss must remain Complete";
          check (snap_ret.canonical_hash = snap_ret_full.canonical_hash)
            "retract fallback canonical_hash must match full fold exactly";

          (* Retention honesty: known_at < min_retained_lsn -> Limited *)
          let retention_cut : Checkpoint.retention_policy =
            { min_retained_lsn = 4L; omitted_lsns = [] }
          in
          let _snap_lim1, cov_lim1, _used_lim1 =
            Checkpoint.reconstruct_with_checkpoint ~dir ~retention:retention_cut
              ~known_at:2L ~valid_at store
          in
          (match cov_lim1 with
          | Checkpoint.Limited { min_retained_lsn; reason } ->
              check (min_retained_lsn = 4L)
                "Limited coverage must report min_retained_lsn = 4";
              check (String.length reason > 0)
                "Limited coverage must include non-empty reason"
          | Checkpoint.Complete ->
              failwith "known_at < min_retained_lsn MUST report Limited, not Complete");

          (* Retention honesty: omitted LSN present -> Limited *)
          let retention_omitted : Checkpoint.retention_policy =
            { min_retained_lsn = 1L; omitted_lsns = [ r1.lsn ] }
          in
          let _snap_lim2, cov_lim2, _used_lim2 =
            Checkpoint.reconstruct_with_checkpoint ~dir
              ~retention:retention_omitted ~known_at:st_ret.committed_lsn
              ~valid_at store
          in
          (match cov_lim2 with
          | Checkpoint.Limited { reason; _ } ->
              check (String.length reason > 0)
                "omitted LSN Limited coverage must include non-empty reason"
          | Checkpoint.Complete ->
              failwith "omitted LSN in range MUST report Limited, not Complete");

          Printf.printf "  [PASS] Checkpoint save/load/list, fast-path fold, retract fallback, Limited coverage & NDJSON\n"))

(* ------------------------------------------------------------------------- *)
(* 3. Pg_projector: DDL, idempotent upsert SQL, convergence & cursor I/O     *)
(* ------------------------------------------------------------------------- *)

let test_pg_projector () =
  let dir = make_temp_dir "recollect_pg" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ddl = Pg_projector.generate_ddl ~stream:"pg.s1" ~entity_types:[ "order" ] in
      check (contains_substring ~needle:"CREATE TABLE" ddl)
        "DDL must contain CREATE TABLE";
      check (contains_substring ~needle:"recollect_checkpoints" ddl)
        "DDL must define recollect_checkpoints table";

      let f1 =
        Frame.make ~lineage:"lin-pg" ~stream:"pg.s1" ~epoch:1L ~lsn:1L
          ~prev_key_lsn:None ~rev:1L ~commit_ts_ms:100L ~valid_from_ms:100L
          ~entity_type:"order" ~key:"ord-1" ~prev_frame_crc:0l
          {|{"status":"open","owner":"alice"}|}
      in
      let f2 =
        Frame.make ~lineage:"lin-pg" ~stream:"pg.s1" ~epoch:1L ~lsn:2L
          ~prev_key_lsn:None ~rev:1L ~commit_ts_ms:200L ~valid_from_ms:200L
          ~entity_type:"order" ~key:"ord-2" ~prev_frame_crc:f1.chain_crc
          {|{"status":"closed","owner":"bob"}|}
      in
      let snap =
        Reconstruct.reconstruct_at_time ~scope:("lin-pg", "pg.s1") ~known_at:2L
          ~valid_at:500L [ f1; f2 ]
      in

      let sql = Pg_projector.generate_upsert_sql snap in
      check (contains_substring ~needle:"BEGIN" sql)
        "upsert SQL must wrap batch in BEGIN transaction";
      check (contains_substring ~needle:"INSERT INTO" sql)
        "upsert SQL must contain INSERT INTO";
      check (contains_substring ~needle:"ON CONFLICT" sql)
        "upsert SQL must be idempotent with ON CONFLICT";
      check (contains_substring ~needle:"recollect_checkpoints" sql)
        "upsert SQL must advance recollect_checkpoints in same transaction";
      check (contains_substring ~needle:"COMMIT" sql)
        "upsert SQL must terminate with COMMIT";
      check (contains_substring ~needle:"ord-1" sql)
        "upsert SQL must include projected key ord-1";
      check (contains_substring ~needle:snap.canonical_hash sql)
        "upsert SQL must record snapshot canonical_hash";

      (* Convergence verification: exact match succeeds, tampered state fails *)
      ignore
        (must_ok "exact convergence must succeed"
           (Pg_projector.verify_convergence ~source:snap
              ~projected_rows:snap.rows));
      let tampered_rows =
        match snap.rows with
        | r :: rest -> { r with payload = "{\"status\":\"tampered\"}" } :: rest
        | [] -> failwith "expected non-empty snapshot rows"
      in
      (match
         Pg_projector.verify_convergence ~source:snap
           ~projected_rows:tampered_rows
       with
      | Ok _ -> failwith "verify_convergence MUST detect tampered projected rows"
      | Error msg ->
          check (String.length msg > 0)
            "divergence error must include diagnostic message");

      (* Durable cursor save / load round-trip *)
      let cursor_path = Filename.concat dir "pg_checkpoint.json" in
      ignore
        (must_ok "save_cursor"
           (Pg_projector.save_cursor ~path:cursor_path ~lineage:snap.lineage
              ~stream:"pg.s1" ~lsn:2L ~hash:snap.canonical_hash));
      (match Pg_projector.load_cursor ~path:cursor_path with
      | None -> failwith "load_cursor must return saved cursor"
      | Some (lin, st, lsn, hash) ->
          check (lin = snap.lineage) "cursor lineage round-trip";
          check (st = "pg.s1") "cursor stream round-trip";
          check (lsn = 2L) "cursor_lsn round-trip";
          check (hash = snap.canonical_hash) "cursor canonical_hash round-trip");

      Printf.printf "  [PASS] Pg_projector DDL, idempotent upsert SQL, convergence & cursor persistence\n")

let () =
  Printf.printf "Running Recollect v0.2 fast-follow tests...\n";
  test_secondary_index ();
  test_checkpoint_and_retention ();
  test_pg_projector ();
  Printf.printf "ALL FAST-FOLLOW TESTS PASSED.\n"
