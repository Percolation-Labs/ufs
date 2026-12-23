(* PostgreSQL projector & continuous /v1/replay feed contract tests. *)

open Recollect
open Recollect_postgres

let check cond msg = if not cond then failwith ("CHECK FAILED: " ^ msg)

let must_ok label = function
  | Ok v -> v
  | Error msg -> failwith (Printf.sprintf "%s failed: %s" label msg)

let must_err label = function
  | Ok _ -> failwith (Printf.sprintf "%s expected Error, got Ok" label)
  | Error msg -> check (String.length msg > 0) (label ^ " error must be non-empty")

let index_sub ~needle hay =
  let nlen = String.length needle and hlen = String.length hay in
  if nlen = 0 then Some 0
  else
    let rec loop i =
      if i + nlen > hlen then None
      else if String.sub hay i nlen = needle then Some i
      else loop (i + 1)
    in
    loop 0

let contains_substring ~needle hay = Option.is_some (index_sub ~needle hay)

let make_temp_dir prefix =
  let path = Filename.temp_file prefix "" in
  Unix.unlink path; Unix.mkdir path 0o755; path

let rec rm_rf path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR -> Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path); Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

(* In-memory relational mirror interpreting Pg_feed SQL transactions. *)
module Mirror = struct
  type row = { rev : int64; lsn : int64; payload : string }
  type t = {
    entities : (string * string * string * string, row) Hashtbl.t;
    feed_log : (string * string * int64, string) Hashtbl.t;
    cursors : (string * string, int64 * int64) Hashtbl.t;
  }

  let create () =
    { entities = Hashtbl.create 16; feed_log = Hashtbl.create 16; cursors = Hashtbl.create 4 }

  let read_quoted s len i =
    incr i;
    let b = Buffer.create 32 in
    let rec loop () =
      if !i >= len then Buffer.contents b
      else if s.[!i] = '\'' then
        if !i + 1 < len && s.[!i + 1] = '\'' then (Buffer.add_char b '\''; i := !i + 2; loop ())
        else (incr i; Buffer.contents b)
      else (Buffer.add_char b s.[!i]; incr i; loop ())
    in
    loop ()

  let parse_tuple s =
    let len = String.length s and i = ref 0 and acc = ref [] in
    let skip_ws () = while !i < len && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done in
    let rec next_val () =
      skip_ws ();
      if !i >= len || s.[!i] = ')' then List.rev !acc
      else
        let v =
          if s.[!i] = '\'' then read_quoted s len i
          else if s.[!i] = 'E' && !i + 1 < len && s.[!i + 1] = '\'' then (incr i; read_quoted s len i)
          else
            let start = !i and depth = ref 0 in
            while !i < len && (!depth > 0 || (s.[!i] <> ',' && s.[!i] <> ')')) do
              if s.[!i] = '(' then incr depth else if s.[!i] = ')' then decr depth;
              incr i
            done;
            String.trim (String.sub s start (!i - start))
        in
        acc := v :: !acc;
        skip_ws ();
        if !i < len && s.[!i] = ',' then (incr i; next_val ()) else List.rev !acc
    in
    next_val ()

  let extract_quoted s =
    let len = String.length s and i = ref 0 and acc = ref [] in
    while !i < len do
      if s.[!i] = '\'' then acc := read_quoted s len i :: !acc else incr i
    done;
    List.rev !acc

  let trailing_int64 s =
    let parts = String.split_on_char ' ' (String.trim s) in
    let last = List.hd (List.rev parts) in
    let clean = if String.ends_with ~suffix:";" last then String.sub last 0 (String.length last - 1) else last in
    Int64.of_string clean

  let values_of stmt =
    match index_sub ~needle:"VALUES (" stmt with
    | Some idx -> parse_tuple (String.sub stmt (idx + 8) (String.length stmt - idx - 8))
    | None -> (
        match index_sub ~needle:"\nSELECT " stmt with
        | Some idx ->
            let rest = String.sub stmt (idx + 8) (String.length stmt - idx - 8) in
            let row = match index_sub ~needle:"\nWHERE " rest with Some w -> String.sub rest 0 w | None -> rest in
            parse_tuple (row ^ ")")
        | None -> failwith ("missing VALUES/SELECT in: " ^ stmt))

  let apply m sql =
    let trimmed = String.trim sql in
    check (String.starts_with ~prefix:"BEGIN;" trimmed) "SQL batch must begin with BEGIN;";
    check (String.ends_with ~suffix:"COMMIT;" trimmed) "SQL batch must end with COMMIT;";
    let stmts = String.split_on_char ';' trimmed |> List.map String.trim in
    List.iter
      (fun st ->
        if String.starts_with ~prefix:"INSERT INTO recollect.entities " st then (
          match values_of st with
          | lin :: stm :: et :: k :: _ep :: rev :: lsn :: _vf :: _vt :: _kd :: _sc :: _au :: pay :: _ ->
              let lsn64 = Int64.of_string lsn and rev64 = Int64.of_string rev in
              let cursor_at_or_above =
                match Hashtbl.find_opt m.cursors (lin, stm) with
                | Some (cur_lsn, _) -> cur_lsn >= lsn64
                | None -> false
              in
              if not cursor_at_or_above then
                let key = (lin, stm, et, k) in
                (match Hashtbl.find_opt m.entities key with
                | Some prev when prev.lsn >= lsn64 -> ()
                | _ -> Hashtbl.replace m.entities key { rev = rev64; lsn = lsn64; payload = pay })
          | _ -> failwith "unexpected recollect.entities VALUES")
        else if String.starts_with ~prefix:"INSERT INTO recollect.feed_log " st then (
          match values_of st with
          | lin :: stm :: lsn :: _ep :: _rv :: _et :: _k :: kd :: _ ->
              let key = (lin, stm, Int64.of_string lsn) in
              if not (Hashtbl.mem m.feed_log key) then Hashtbl.replace m.feed_log key kd
          | _ -> failwith "unexpected recollect.feed_log VALUES")
        else if String.starts_with ~prefix:"INSERT INTO recollect.feed_cursor " st then (
          match values_of st with
          | lin :: stm :: lsn :: cnt :: _ ->
              let lsn64 = Int64.of_string lsn and cnt64 = Int64.of_string cnt in
              (match Hashtbl.find_opt m.cursors (lin, stm) with
              | Some (prev_lsn, _) when prev_lsn >= lsn64 -> ()
              | _ -> Hashtbl.replace m.cursors (lin, stm) (lsn64, cnt64))
          | _ -> failwith "unexpected recollect.feed_cursor VALUES")
        else if String.starts_with ~prefix:"DELETE FROM recollect.entities WHERE " st then (
          match extract_quoted st with
          | [ lin; stm; et; k ] when contains_substring ~needle:"AND lsn < " st ->
              let lim = trailing_int64 st in
              (match Hashtbl.find_opt m.entities (lin, stm, et, k) with
              | Some r when r.lsn < lim -> Hashtbl.remove m.entities (lin, stm, et, k)
              | _ -> ())
          | [ lin; stm ] when contains_substring ~needle:"AND lsn = " st ->
              let target = trailing_int64 st in
              let rm = Hashtbl.fold (fun ((l, s, _, _) as key) r acc ->
                if l = lin && s = stm && r.lsn = target then key :: acc else acc) m.entities [] in
              List.iter (Hashtbl.remove m.entities) rm
          | [ lin; stm ] ->
              let rm = Hashtbl.fold (fun ((l, s, _, _) as key) _ acc ->
                if l = lin && s = stm then key :: acc else acc) m.entities [] in
              List.iter (Hashtbl.remove m.entities) rm
          | _ -> ())
        else if String.starts_with ~prefix:"DELETE FROM recollect.feed_log WHERE " st then (
          match extract_quoted st with
          | [ lin; stm ] ->
              let rm = Hashtbl.fold (fun ((l, s, _) as key) _ acc ->
                if l = lin && s = stm then key :: acc else acc) m.feed_log [] in
              List.iter (Hashtbl.remove m.feed_log) rm
          | _ -> ())
        else if String.starts_with ~prefix:"DELETE FROM recollect.feed_cursor WHERE " st then (
          match extract_quoted st with
          | [ lin; stm ] -> Hashtbl.remove m.cursors (lin, stm)
          | _ -> ()))
      stmts;
    Ok ()

  let snapshot_state m =
    let ents = Hashtbl.fold (fun k v acc -> (k, v) :: acc) m.entities [] |> List.sort compare in
    let logs = Hashtbl.fold (fun k v acc -> (k, v) :: acc) m.feed_log [] |> List.sort compare in
    let curs = Hashtbl.fold (fun k v acc -> (k, v) :: acc) m.cursors [] |> List.sort compare in
    (ents, logs, curs)
end

let test_snapshot_projector dir =
  let ddl = Pg_projector.generate_ddl ~stream:"pg.s1" ~entity_types:[ "order" ] in
  check (contains_substring ~needle:"CREATE TABLE" ddl) "DDL must contain CREATE TABLE";
  check (contains_substring ~needle:"recollect_checkpoints" ddl) "DDL must define recollect_checkpoints";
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
    Reconstruct.reconstruct_at_time ~scope:("lin-pg", "pg.s1") ~known_at:2L ~valid_at:500L [ f1; f2 ]
  in
  let sql = Pg_projector.generate_upsert_sql snap in
  List.iter (fun (n, m) -> check (contains_substring ~needle:n sql) m)
    [ ("BEGIN", "BEGIN"); ("INSERT INTO", "INSERT"); ("ON CONFLICT", "ON CONFLICT");
      ("recollect_checkpoints", "checkpoints"); ("COMMIT", "COMMIT"); ("ord-1", "ord-1");
      (snap.canonical_hash, "canonical_hash") ];
  ignore (must_ok "exact convergence" (Pg_projector.verify_convergence ~source:snap ~projected_rows:snap.rows));
  let tampered = match snap.rows with r :: tl -> { r with payload = {|{"status":"tampered"}|} } :: tl | [] -> [] in
  must_err "tampered convergence" (Pg_projector.verify_convergence ~source:snap ~projected_rows:tampered);
  let cpath = Filename.concat dir "pg_checkpoint.json" in
  ignore (must_ok "save_cursor"
    (Pg_projector.save_cursor ~path:cpath ~lineage:snap.lineage ~stream:"pg.s1" ~lsn:2L ~hash:snap.canonical_hash));
  match Pg_projector.load_cursor ~path:cpath with
  | Some (lin, st, lsn, hash) ->
      check (lin = snap.lineage && st = "pg.s1" && lsn = 2L && hash = snap.canonical_hash) "cursor round-trip"
  | None -> failwith "load_cursor returned None"

let test_continuous_feed dir =
  let mk ~lsn ~rev ~entity_type ~key ?(kind = Frame.Live) ~prev payload =
    Frame.make ~lineage:"lin-feed" ~stream:"pg.s1" ~epoch:1L ~lsn ~prev_key_lsn:None ~rev
      ~commit_ts_ms:(Int64.mul lsn 100L) ~valid_from_ms:(Int64.mul lsn 100L) ~entity_type ~key
      ~kind ~schema:"app.v1" ~author:"ufs" ~prev_frame_crc:prev payload
  in
  let f1 = mk ~lsn:1L ~rev:1L ~entity_type:"message" ~key:"msg-1" ~prev:0l {|{"text":"hello"}|} in
  let f2 = mk ~lsn:2L ~rev:1L ~entity_type:"message" ~key:"msg-2" ~prev:f1.chain_crc {|{"text":"drop me"}|} in
  let f3 = mk ~lsn:3L ~rev:2L ~entity_type:"message" ~key:"msg-1" ~prev:f2.chain_crc {|{"text":"updated, O'Brien"}|} in
  let f4 = mk ~lsn:4L ~rev:1L ~entity_type:"order" ~key:"ord-1" ~prev:f3.chain_crc {|{"amt":42}|} in
  let f5 = mk ~lsn:5L ~rev:2L ~entity_type:"message" ~key:"msg-2" ~kind:Frame.Tombstone ~prev:f4.chain_crc "" in
  let f6 = mk ~lsn:6L ~rev:2L ~entity_type:"order" ~key:"ord-1" ~kind:(Frame.Retract 4L) ~prev:f5.chain_crc "" in
  let all_frames = [ f1; f2; f3; f4; f5; f6 ] in
  (* 1. Replay JSON parsing round-trip & lineage mismatch rejection *)
  let replay_body =
    Http_json.json_to_string
      (Http_json.JObject [
         ("lineage", Http_json.JString "lin-feed"); ("committed_lsn", Http_json.JInt 6L);
         ("frames", Http_json.JArray (List.map Http_codec.frame_to_json all_frames));
       ])
  in
  let parsed, committed = must_ok "parse_replay_json" (Pg_feed.parse_replay_json replay_body) in
  check (committed = 6L && List.length parsed = 6) "parsed 6 frames at committed_lsn=6";
  check ((List.nth parsed 4).kind = Frame.Tombstone) "tombstone kind decoded";
  check ((List.nth parsed 5).kind = Frame.Retract 4L) "retract target_lsn decoded";
  let bad_replay =
    Http_json.json_to_string
      (Http_json.JObject [
         ("lineage", Http_json.JString "lin-other"); ("committed_lsn", Http_json.JInt 1L);
         ("frames", Http_json.JArray [ Http_codec.frame_to_json f1 ]);
       ])
  in
  must_err "replay top lineage mismatch" (Pg_feed.parse_replay_json bad_replay);
  (* 2. Incremental Live, update, Tombstone, Retract & atomic cursor *)
  let mirror_inc = Mirror.create () in
  let c0 = Pg_feed.empty_cursor () in
  let b1 = must_ok "batch1" (Pg_feed.apply_delta ~cursor:c0 ~frames:[ f1; f2 ] ~apply_sql:(Mirror.apply mirror_inc) ()) in
  check (b1.next_cursor.lineage = "lin-feed" && b1.next_cursor.last_lsn = 2L && b1.next_cursor.applied_frames = 2L)
    "batch1 adopted lineage and advanced cursor";
  check (contains_substring ~needle:"CREATE SCHEMA IF NOT EXISTS recollect;" b1.sql) "recollect schema created";
  check (contains_substring ~needle:"WHERE recollect.entities.lsn < EXCLUDED.lsn;" b1.sql) "monotonic LSN guard";
  check (contains_substring ~needle:"CREATE TABLE IF NOT EXISTS recollect.message" b1.sql) "clean per-type table inside schema";
  check (contains_substring ~needle:"CREATE OR REPLACE VIEW recollect.refs" b1.sql) "recollect.refs view present";
  check (contains_substring ~needle:"recollect.feed_cursor" b1.sql) "cursor updated in same tx";
  let cur_pos = Option.get (index_sub ~needle:"INSERT INTO recollect.feed_cursor" b1.sql) in
  let com_pos = Option.get (index_sub ~needle:"COMMIT;" b1.sql) in
  check (cur_pos < com_pos) "cursor advance must occur before COMMIT";
  let b2 = must_ok "batch2" (Pg_feed.apply_delta ~cursor:b1.next_cursor ~frames:[ f3; f4 ] ~apply_sql:(Mirror.apply mirror_inc) ()) in
  let b3 = must_ok "batch3" (Pg_feed.apply_delta ~cursor:b2.next_cursor ~frames:[ f5 ] ~apply_sql:(Mirror.apply mirror_inc) ()) in
  check (contains_substring ~needle:"DELETE FROM recollect.entities" b3.sql && contains_substring ~needle:"AND lsn < 5;" b3.sql)
    "tombstone emits guarded DELETE";
  let b4 = must_ok "batch4" (Pg_feed.apply_delta ~cursor:b3.next_cursor ~frames:[ f6 ] ~apply_sql:(Mirror.apply mirror_inc) ()) in
  check (contains_substring ~needle:"DELETE FROM recollect.entities" b4.sql && contains_substring ~needle:"AND lsn = 4;" b4.sql)
    "retract emits targeted lsn DELETE";
  (* Idempotent re-application of older batch must not regress state *)
  ignore (must_ok "idempotent replay b1" (Mirror.apply mirror_inc b1.sql));
  (* 3. Fail-closed checks: lineage mismatch, non-monotonic LSN, failing sink *)
  let evil = Frame.make ~lineage:"lin-evil" ~stream:"pg.s1" ~epoch:1L ~lsn:7L ~prev_key_lsn:None ~rev:1L
    ~commit_ts_ms:700L ~valid_from_ms:700L ~entity_type:"message" ~key:"m" ~prev_frame_crc:0l "{}" in
  must_err "lineage mismatch" (Pg_feed.generate_delta_sql ~cursor:b4.next_cursor ~frames:[ evil ] ());
  must_err "non-monotonic lsn" (Pg_feed.generate_delta_sql ~cursor:b4.next_cursor ~frames:[ f3 ] ());
  must_err "failing sink" (Pg_feed.apply_delta ~cursor:c0 ~frames:[ f1 ] ~apply_sql:(fun _ -> Error "pg down") ());
  (* 4. SQL-dir sink and atomic feed cursor persistence *)
  let sql_dir = Filename.concat dir "sql_batches" in
  let written = must_ok "write_sql_dir_sink" (Pg_feed.write_sql_dir_sink ~dir:sql_dir b2) in
  check (Filename.basename written = "batch-3-4.sql" && Sys.file_exists written) "batch-3-4.sql written";
  let fcur = Filename.concat dir "feed_cursor.json" in
  ignore (must_ok "save_feed_cursor" (Pg_feed.save_feed_cursor ~path:fcur b4.next_cursor));
  check (Pg_feed.load_feed_cursor ~path:fcur = Some b4.next_cursor) "feed cursor round-trip";
  (* 5. Drop-and-rebuild from LSN 0 converges to identical state *)
  let mirror_rb = Mirror.create () in
  Hashtbl.replace mirror_rb.entities ("lin-feed", "pg.s1", "message", "stale-row") { rev = 99L; lsn = 99L; payload = "stale" };
  let rb = must_ok "rebuild" (Pg_feed.apply_rebuild ~stream:"pg.s1" ~frames:all_frames ~apply_sql:(Mirror.apply mirror_rb) ()) in
  check (rb.from_lsn = 0L && rb.to_lsn = 6L && rb.frame_count = 6) "rebuild metadata";
  let inc_ents, inc_logs, inc_curs = Mirror.snapshot_state mirror_inc in
  let rb_ents, rb_logs, rb_curs = Mirror.snapshot_state mirror_rb in
  check (inc_ents = rb_ents && inc_logs = rb_logs && inc_curs = rb_curs)
    "rebuild entities, feed_log, and feed_cursor match incremental feed";
  match inc_ents with
  | [ ((_, _, et, k), (r : Mirror.row)) ] ->
      check (et = "message" && k = "msg-1" && r.rev = 2L && r.lsn = 3L
             && r.payload = {|{"text":"updated, O'Brien"}|})
        "only updated msg-1 remains live after tombstone + retract"
  | _ -> failwith "expected exactly 1 remaining live row"

let () =
  let dir = make_temp_dir "recollect_pg" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    test_snapshot_projector dir;
    test_continuous_feed dir;
    Printf.printf "PASS: Pg_projector & Pg_feed continuous SQL/cursor/rebuild tests\n")
