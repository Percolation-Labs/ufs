(* PostgreSQL application projector contract test: DDL, idempotent upsert SQL,
   BLAKE2B-256 convergence verification, and durable cursor persistence. *)

open Recollect
open Recollect_postgres

let check cond msg = if not cond then failwith ("CHECK FAILED: " ^ msg)

let must_ok label = function
  | Ok v -> v
  | Error msg -> failwith (Printf.sprintf "%s failed: %s" label msg)

let contains_substring ~needle hay =
  let nlen = String.length needle and hlen = String.length hay in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub hay i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let make_temp_dir prefix =
  let path = Filename.temp_file prefix "" in
  Unix.unlink path;
  Unix.mkdir path 0o755;
  path

let rec rm_rf path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let () =
  let dir = make_temp_dir "recollect_pg" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ddl = Pg_projector.generate_ddl ~stream:"pg.s1" ~entity_types:[ "order" ] in
      check (contains_substring ~needle:"CREATE TABLE" ddl) "DDL must contain CREATE TABLE";
      check (contains_substring ~needle:"recollect_checkpoints" ddl)
        "DDL must define recollect_checkpoints table";
      let f1 =
        Frame.make ~lineage:"lin-pg" ~stream:"pg.s1" ~epoch:1L ~lsn:1L ~prev_key_lsn:None ~rev:1L
          ~commit_ts_ms:100L ~valid_from_ms:100L ~entity_type:"order" ~key:"ord-1"
          ~prev_frame_crc:0l {|{"status":"open","owner":"alice"}|}
      in
      let f2 =
        Frame.make ~lineage:"lin-pg" ~stream:"pg.s1" ~epoch:1L ~lsn:2L ~prev_key_lsn:None ~rev:1L
          ~commit_ts_ms:200L ~valid_from_ms:200L ~entity_type:"order" ~key:"ord-2"
          ~prev_frame_crc:f1.chain_crc {|{"status":"closed","owner":"bob"}|}
      in
      let snap =
        Reconstruct.reconstruct_at_time ~scope:("lin-pg", "pg.s1") ~known_at:2L ~valid_at:500L
          [ f1; f2 ]
      in
      let sql = Pg_projector.generate_upsert_sql snap in
      List.iter
        (fun (needle, msg) -> check (contains_substring ~needle sql) msg)
        [
          ("BEGIN", "upsert SQL must wrap batch in BEGIN transaction");
          ("INSERT INTO", "upsert SQL must contain INSERT INTO");
          ("ON CONFLICT", "upsert SQL must be idempotent with ON CONFLICT");
          ("recollect_checkpoints", "upsert SQL must advance recollect_checkpoints");
          ("COMMIT", "upsert SQL must terminate with COMMIT");
          ("ord-1", "upsert SQL must include projected key ord-1");
          (snap.canonical_hash, "upsert SQL must record snapshot canonical_hash");
        ];
      ignore
        (must_ok "exact convergence must succeed"
           (Pg_projector.verify_convergence ~source:snap ~projected_rows:snap.rows));
      let tampered_rows =
        match snap.rows with
        | r :: rest -> { r with payload = "{\"status\":\"tampered\"}" } :: rest
        | [] -> failwith "expected non-empty snapshot rows"
      in
      (match Pg_projector.verify_convergence ~source:snap ~projected_rows:tampered_rows with
      | Ok _ -> failwith "verify_convergence MUST detect tampered projected rows"
      | Error msg -> check (String.length msg > 0) "divergence error must be non-empty");
      let cursor_path = Filename.concat dir "pg_checkpoint.json" in
      ignore
        (must_ok "save_cursor"
           (Pg_projector.save_cursor ~path:cursor_path ~lineage:snap.lineage ~stream:"pg.s1"
              ~lsn:2L ~hash:snap.canonical_hash));
      (match Pg_projector.load_cursor ~path:cursor_path with
      | None -> failwith "load_cursor must return saved cursor"
      | Some (lin, st, lsn, hash) ->
          check (lin = snap.lineage) "cursor lineage round-trip";
          check (st = "pg.s1") "cursor stream round-trip";
          check (lsn = 2L) "cursor_lsn round-trip";
          check (hash = snap.canonical_hash) "cursor canonical_hash round-trip");
      Printf.printf "PASS: Pg_projector DDL, upsert SQL, convergence & cursor persistence\n")
