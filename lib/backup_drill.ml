(* Automated full-store backup and point-in-time restore verification drills. *)

open Http_json

type probe = {
  known_at : int64; valid_at : int64; expected_hash : string; policy : Reconstruct.retraction_policy;
}

type backup_manifest = {
  version : int; lineage : string; stream : string; committed_lsn : int64; record_count : int;
  blake2b_256 : string; sealed_segments : int list; active_ndjson : string option;
  checkpoint_file : string option; created_at_ms : int64;
}

type drill_report = {
  ok : bool; lineage : string; stream : string; rpo_lsn : int64; restored_records : int;
  blake2b_256 : string; omitted_preserved : int; probes_verified : int; duration_ms : float;
}

let ( let* ) = Result.bind
let ( and* ) a b = match (a, b) with Ok x, Ok y -> Ok (x, y) | Error e, _ -> Error e | _, Error e -> Error e
let manifest_filename = "backup.manifest"
let active_tail_filename = "active-tail.ndjson"
let tmp_seq = ref 0

let file_digest path = Digest.BLAKE256.to_hex (Digest.BLAKE256.file path)
let read_file path =
  try Ok (In_channel.with_open_bin path In_channel.input_all) with Sys_error e -> Error e

let atomic_write ~path content =
  let dir = Filename.dirname path in
  let* () = Disk_io.mkdir_p dir in
  incr tmp_seq;
  let tmp = Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !tmp_seq in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 and closed = ref false in
    Fun.protect ~finally:(fun () ->
        if not !closed then (try Unix.close fd with Unix.Unix_error _ -> ());
        if Sys.file_exists tmp then (try Unix.unlink tmp with Unix.Unix_error _ -> ()))
      (fun () ->
        Disk_io.write_all fd (Bytes.unsafe_of_string content) 0 (String.length content);
        Disk_io.fsync_fd fd; closed := true; Unix.close fd; Unix.rename tmp path; Disk_io.fsync_dir dir; Ok ())
  with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s(%s): %s" fn path (Unix.error_message e))

let manifest_body_fields (m : backup_manifest) =
  [
    ("version", JInt (Int64.of_int m.version)); ("lineage", JString m.lineage);
    ("stream", JString m.stream); ("committed_lsn", JInt m.committed_lsn);
    ("record_count", JInt (Int64.of_int m.record_count)); ("blake2b_256", JString m.blake2b_256);
    ("sealed_segments", JArray (List.map (fun id -> JInt (Int64.of_int id)) m.sealed_segments));
    ("active_ndjson", Option.fold ~none:JNull ~some:(fun s -> JString s) m.active_ndjson);
    ("checkpoint_file", Option.fold ~none:JNull ~some:(fun s -> JString s) m.checkpoint_file);
    ("created_at_ms", JInt m.created_at_ms);
  ]

let manifest_digest m =
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string (json_to_string (JObject (manifest_body_fields m))))

let encode_manifest m =
  json_to_string (JObject (manifest_body_fields m @ [ ("manifest_digest", JString (manifest_digest m)) ])) ^ "\n"

let req_str fs k = match List.assoc_opt k fs with Some (JString s) -> Ok s | _ -> Error ("missing string " ^ k)
let req_i64 fs k = match List.assoc_opt k fs with Some (JInt n) -> Ok n | _ -> Error ("missing int " ^ k)
let opt_str fs k = match List.assoc_opt k fs with Some JNull | None -> Ok None | Some (JString s) -> Ok (Some s) | _ -> Error ("bad optional string " ^ k)

let req_int_list fs k =
  match List.assoc_opt k fs with
  | Some (JArray xs) ->
      let rec go acc = function
        | [] -> Ok (List.rev acc) | JInt n :: tl -> go (Int64.to_int n :: acc) tl
        | _ -> Error ("non-int in " ^ k)
      in go [] xs
  | _ -> Error ("missing int array " ^ k)

let read_manifest ~backup_dir =
  let* raw = read_file (Filename.concat backup_dir manifest_filename) in
  match Json_parser.parse raw with
  | Error e -> Error e
  | Ok (JObject fs) ->
      let* version = req_i64 fs "version" and* lineage = req_str fs "lineage" in
      let* stream = req_str fs "stream" and* committed_lsn = req_i64 fs "committed_lsn" in
      let* record_count = req_i64 fs "record_count" and* blake2b_256 = req_str fs "blake2b_256" in
      let* sealed_segments = req_int_list fs "sealed_segments" and* active_ndjson = opt_str fs "active_ndjson" in
      let* checkpoint_file = opt_str fs "checkpoint_file" and* created_at_ms = req_i64 fs "created_at_ms" in
      let* digest = req_str fs "manifest_digest" in
      let m = { version = Int64.to_int version; lineage; stream; committed_lsn;
        record_count = Int64.to_int record_count; blake2b_256; sealed_segments;
        active_ndjson; checkpoint_file; created_at_ms } in
      if m.version <> 1 then Error (Printf.sprintf "unsupported backup manifest version %d" m.version)
      else if not (String.equal (manifest_digest m) digest) then Error "backup.manifest digest mismatch"
      else Ok m
  | Ok _ -> Error "backup.manifest must be a JSON object"

let encode_ndjson_frames frames =
  let buf = Buffer.create (max 64 (List.length frames * 256)) in
  List.iter (fun f -> Buffer.add_string buf (Frame_ndjson.encode f); Buffer.add_char buf '\n') frames;
  Buffer.contents buf

let backup_store store ~backup_dir ?(include_checkpoint = true) () =
  let* () = Disk_io.mkdir_p backup_dir in
  let* record_count, committed_lsn, blake2b_256 = Disk_store.verify_disk store in
  let st = Disk_store.stats store in
  let* _paths = Cold_exporter.export store ~dir:backup_dir ~format:Cold_exporter.Ndjson in
  let sealed = Disk_store.sealed_segments store in
  let sealed_ids = List.map (fun (s : Disk_segment_index.t) -> s.id) sealed in
  let last_sealed_lsn = match List.rev sealed with [] -> 0L | last :: _ -> last.last_lsn in
  let tail_frames = Disk_store.replay store ~after_lsn:last_sealed_lsn ~limit:max_int in
  let active_path = Filename.concat backup_dir active_tail_filename in
  let active_manifest = active_path ^ ".manifest" in
  let* active_ndjson =
    match tail_frames with
    | [] ->
        (try Unix.unlink active_path with Unix.Unix_error _ -> ());
        (try Unix.unlink active_manifest with Unix.Unix_error _ -> ());
        Ok None
    | frames ->
        let* () = atomic_write ~path:active_path (encode_ndjson_frames frames) in
        let meta = String.concat "\n" [
          "recollect-active-tail-v1"; Frame_ndjson.string st.lineage; Frame_ndjson.string st.stream;
          Int64.to_string last_sealed_lsn; Int64.to_string committed_lsn; file_digest active_path; "";
        ] in
        let* () = atomic_write ~path:active_manifest meta in
        Ok (Some active_tail_filename)
  in
  let* checkpoint_file =
    if not include_checkpoint then Ok None
    else
      let* ckpt = Checkpoint.save ~dir:(Filename.concat backup_dir "checkpoint") store in
      Ok (Some (Printf.sprintf "checkpoint/checkpoints/ckpt-%Ld.rcl" ckpt.cursor_lsn))
  in
  let m = { version = 1; lineage = st.lineage; stream = st.stream; committed_lsn; record_count;
    blake2b_256; sealed_segments = sealed_ids; active_ndjson; checkpoint_file;
    created_at_ms = Int64.of_float (Unix.gettimeofday () *. 1000.0) } in
  let* () = atomic_write ~path:(Filename.concat backup_dir manifest_filename) (encode_manifest m) in
  Ok m

let hex_val = function
  | '0' .. '9' as c -> Some (Char.code c - 48) | 'a' .. 'f' as c -> Some (Char.code c - 87)
  | 'A' .. 'F' as c -> Some (Char.code c - 55) | _ -> None

let hex_decode s =
  let n = String.length s in
  if n mod 2 <> 0 then Error "odd-length record_hex"
  else let b = Bytes.create (n / 2) in
    let rec go i =
      if i >= n then Ok (Bytes.unsafe_to_string b)
      else match (hex_val s.[i], hex_val s.[i + 1]) with
      | Some hi, Some lo -> Bytes.set b (i / 2) (Char.chr ((hi lsl 4) lor lo)); go (i + 2)
      | _ -> Error "invalid hex character in record_hex"
    in go 0

let decode_ndjson_file ~path ~prev_lsn ~prev_crc =
  let* raw = read_file path in
  let lines = String.split_on_char '\n' raw |> List.filter (fun l -> String.trim l <> "") in
  let rec go lsn crc acc = function
    | [] -> Ok (List.rev acc, lsn, crc)
    | line :: tl -> (
        match Json_parser.parse line with
        | Error e -> Error e
        | Ok (JObject fs) ->
            let* hex = req_str fs "record_hex" in
            let* wire = hex_decode hex in
            let* f = Frame.decode_and_verify ~expected_prev_crc:crc wire in
            if f.lsn <> Int64.succ lsn then
              Error (Printf.sprintf "non-contiguous LSN in %s: expected %Ld got %Ld" path (Int64.succ lsn) f.lsn)
            else go f.lsn f.chain_crc (f :: acc) tl
        | Ok _ -> Error ("invalid NDJSON line in " ^ path))
  in go prev_lsn prev_crc [] lines

let verify_sealed_segment ~backup_dir (m : backup_manifest) seg_id ~prev_lsn ~prev_crc =
  let path = Filename.concat backup_dir (Printf.sprintf "seg-%08d.ndjson" seg_id) in
  let* raw_meta = read_file (path ^ ".manifest") in
  match String.split_on_char '\n' raw_meta with
  | [ "recollect-export-v1-byte-strings"; lin; str; id_s; seg_dig; file_dig; "" ] ->
      if lin <> Frame_ndjson.string m.lineage || str <> Frame_ndjson.string m.stream || id_s <> string_of_int seg_id
      then Error (Printf.sprintf "segment %d manifest identity mismatch" seg_id)
      else if not (Sys.file_exists path) then Error (Printf.sprintf "missing segment %d ndjson" seg_id)
      else if file_digest path <> file_dig then Error (Printf.sprintf "segment %d ndjson digest mismatch" seg_id)
      else
        let* frames, next_lsn, next_crc = decode_ndjson_file ~path ~prev_lsn ~prev_crc in
        if Crc.blake2b_256_hex (List.map Frame.digest_material frames) <> seg_dig
        then Error (Printf.sprintf "segment %d frame digest mismatch" seg_id)
        else Ok (frames, next_lsn, next_crc)
  | _ -> Error (Printf.sprintf "malformed manifest for segment %d" seg_id)

let verify_active_tail ~backup_dir (m : backup_manifest) ~prev_lsn ~prev_crc =
  match m.active_ndjson with
  | None -> Ok ([], prev_lsn, prev_crc)
  | Some fname -> (
      let path = Filename.concat backup_dir fname in
      let* raw_meta = read_file (path ^ ".manifest") in
      match String.split_on_char '\n' raw_meta with
      | [ "recollect-active-tail-v1"; lin; str; after_s; commit_s; file_dig; "" ] ->
          if lin <> Frame_ndjson.string m.lineage || str <> Frame_ndjson.string m.stream
             || after_s <> Int64.to_string prev_lsn || commit_s <> Int64.to_string m.committed_lsn
          then Error "active tail manifest identity mismatch"
          else if not (Sys.file_exists path) then Error "missing active tail ndjson"
          else if file_digest path <> file_dig then Error "active tail ndjson digest mismatch"
          else decode_ndjson_file ~path ~prev_lsn ~prev_crc
      | _ -> Error "malformed active tail manifest")

let input_of_frame (f : Frame.t) : Disk_store.append_input =
  { request_id = f.request_id; commit_ts_ms = f.commit_ts_ms; valid_from_ms = f.valid_from_ms;
    valid_to_ms = f.valid_to_ms; entity_type = f.entity_type; key = f.key; kind = f.kind;
    schema = f.schema; author = f.author; basis = f.basis; refs = f.refs; payload = f.payload;
    expected_rev = None; expected_lsn = None }

let replay_frames store frames =
  let check (f : Frame.t) = function
    | Disk_store.Committed r when (not r.deduplicated) && r.lsn = f.lsn && r.rev = f.rev -> Ok ()
    | Disk_store.Committed r -> Error (Printf.sprintf "replay cursor mismatch at lsn %Ld (got %Ld)" f.lsn r.lsn)
    | Disk_store.Rejected msg -> Error (Printf.sprintf "replay rejected at lsn %Ld: %s" f.lsn msg)
    | Disk_store.Unresolved { reason; _ } -> Error (Printf.sprintf "replay unresolved at lsn %Ld: %s" f.lsn reason)
  in
  let rec go = function
    | [] -> Ok ()
    | f :: tl ->
        let out =
          if f.Frame.epoch > 1L && String.trim f.request_id <> "" then
            match Disk_store.apply_raft_batch store ~raft_index:f.lsn ~raft_term:f.epoch [ input_of_frame f ] with
            | [ o ] -> o | _ -> Disk_store.Rejected "internal replay error"
          else Disk_store.append store (input_of_frame f)
        in
        let* () = check f out in
        go tl
  in go frames

let verify_probes ~lineage ~stream frames probes =
  let rec go n = function
    | [] -> Ok n
    | p :: tl ->
        let snap = Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~retraction_policy:p.policy
                     ~known_at:p.known_at ~valid_at:p.valid_at frames in
        if String.equal snap.canonical_hash p.expected_hash then go (n + 1) tl
        else Error (Printf.sprintf "probe mismatch at (%Ld,%Ld)" p.known_at p.valid_at)
  in go 0 probes

let restore_and_verify ~backup_dir ~restore_dir ?(probes = []) () =
  let t0 = Unix.gettimeofday () in
  if Sys.file_exists (Filename.concat restore_dir "meta.rcl") then Error "restore_dir already contains a store"
  else
    let* m = read_manifest ~backup_dir in
    let* () =
      match m.checkpoint_file with
      | None -> Ok ()
      | Some rel ->
          let* ckpt = Checkpoint.load_file (Filename.concat backup_dir rel) in
          if ckpt.lineage <> m.lineage || ckpt.stream <> m.stream || ckpt.cursor_lsn <> m.committed_lsn
          then Error "backup checkpoint metadata mismatch" else Ok ()
    in
    let rec load_sealed lsn crc acc = function
      | [] -> Ok (List.rev acc, lsn, crc)
      | id :: tl ->
          let* fs, n_lsn, n_crc = verify_sealed_segment ~backup_dir m id ~prev_lsn:lsn ~prev_crc:crc in
          load_sealed n_lsn n_crc (List.rev_append fs acc) tl
    in
    let* sealed_fs, s_lsn, s_crc = load_sealed 0L 0l [] m.sealed_segments in
    let* tail_fs, f_lsn, _ = verify_active_tail ~backup_dir m ~prev_lsn:s_lsn ~prev_crc:s_crc in
    let all_frames = sealed_fs @ tail_fs in
    if f_lsn <> m.committed_lsn || List.length all_frames <> m.record_count then
      Error "decoded backup frame count or committed_lsn does not match manifest"
    else
      let* store = Disk_store.open_store ~dir:restore_dir ~lineage:m.lineage ~stream:m.stream () in
      Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
          let* () = replay_frames store all_frames in
          let* restored_records, restored_lsn, restored_blake = Disk_store.verify_disk store in
          if restored_records <> m.record_count || restored_lsn <> m.committed_lsn
             || not (String.equal restored_blake m.blake2b_256)
          then Error "restored store digest/LSN/count mismatch against backup.manifest"
          else
            let rframes = Disk_store.committed_frames store in
            let omitted_preserved, resurrected =
              List.fold_left (fun (om, bad) (f : Frame.t) ->
                  match f.kind with Frame.Omitted _ -> (om + 1, bad || f.payload <> "") | _ -> (om, bad))
                (0, false) rframes
            in
            if resurrected then Error "omitted frame payload was resurrected during restore"
            else
              let* probes_verified = verify_probes ~lineage:m.lineage ~stream:m.stream rframes probes in
              Ok { ok = true; lineage = m.lineage; stream = m.stream; rpo_lsn = restored_lsn;
                   restored_records; blake2b_256 = restored_blake; omitted_preserved; probes_verified;
                   duration_ms = (Unix.gettimeofday () -. t0) *. 1000.0 })

let report_to_json (r : drill_report) : Http_json.json =
  JObject [ ("ok", JBool r.ok); ("lineage", JString r.lineage); ("stream", JString r.stream);
    ("rpo_lsn", JInt r.rpo_lsn); ("restored_records", JInt (Int64.of_int r.restored_records));
    ("blake2b_256", JString r.blake2b_256); ("omitted_preserved", JInt (Int64.of_int r.omitted_preserved));
    ("probes_verified", JInt (Int64.of_int r.probes_verified)); ("duration_ms", JFloat r.duration_ms) ]
