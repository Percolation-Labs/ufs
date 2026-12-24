open Disk_io

type recovered = {
  frames : Frame.t list;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
}

type stream_summary = {
  record_count : int;
  first_lsn : int64;
  first_prev_crc : int32;
  last_lsn : int64;
  last_crc : int32;
  end_offset : int;
  truncated_bytes : int;
  min_valid : int64 option;
  max_valid : int64 option;
  has_retractions : bool;
  has_dependencies : bool;
  has_bounded_validity : bool;
  digest : string;
}

let magic = "RCL1\000\001\000\000"

(* 64 KiB buffered sequential reader + reusable scratch buffer: zero per-frame temp buffers. *)
type reader = { fd : Unix.file_descr; buf : bytes; mutable pos : int; mutable len : int; mutable scratch : bytes }

let make_reader ?(buf_size = 65536) fd =
  { fd; buf = Bytes.create buf_size; pos = 0; len = 0; scratch = Bytes.create 4096 }

let rec read_exact_buf r dst off n =
  if n = 0 then ()
  else
    let avail = r.len - r.pos in
    if avail > 0 then (
      let take = min avail n in
      Bytes.blit r.buf r.pos dst off take;
      r.pos <- r.pos + take;
      read_exact_buf r dst (off + take) (n - take))
    else if n >= Bytes.length r.buf then (
      if not (read_exact_fd r.fd dst off n) then failwith "short committed read")
    else
      let rec fill () =
        match Unix.read r.fd r.buf 0 (Bytes.length r.buf) with
        | 0 -> failwith "short committed read"
        | k -> r.pos <- 0; r.len <- k
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> fill ()
      in
      fill ();
      read_exact_buf r dst off n

let read_bytes r n =
  let b = Bytes.create n in
  read_exact_buf r b 0 n;
  b

let read_frame ?(any_prev = false) r remaining previous prev_epoch (m : Disk_meta.t) =
  if remaining < 8 then failwith "incomplete committed entry";
  read_exact_buf r r.scratch 0 4;
  let n = Int32.to_int (Bytes.get_int32_be r.scratch 0) in
  if n <= 0 || n > 16 * 1024 * 1024 || n + 8 > remaining then
    failwith "invalid committed entry length";
  let total = n + 8 in
  if total > Bytes.length r.scratch then (
    let next = Bytes.create (max total (Bytes.length r.scratch * 2)) in
    Bytes.blit r.scratch 0 next 0 4; r.scratch <- next);
  read_exact_buf r r.scratch 4 (n + 4);
  let crc = Bytes.get_int32_be r.scratch (4 + n) in
  if Crc.crc32c_sub (Bytes.unsafe_to_string r.scratch) 0 (4 + n) <> crc then
    failwith "committed entry checksum mismatch";
  let payload_s = Bytes.sub_string r.scratch 4 n in
  let f =
    match Frame.decode_and_verify ~any_prev ~expected_prev_crc:previous payload_s with
    | Ok f -> f
    | Error e -> failwith e
  in
  let epoch_ok =
    if m.applied_raft_term > 0L then f.epoch >= max 1L prev_epoch && f.epoch <= m.applied_raft_term
    else f.epoch = m.epoch
  in
  if f.lineage <> m.lineage || f.stream <> m.stream || not epoch_ok then
    failwith "committed frame identity mismatch";
  (f, payload_s, total)

let recovery_error (m : Disk_meta.t) e =
  Error
    ("Recovery refused; original committed bytes preserved: " ^ e
    ^ if m.committed_bytes = None then "; legacy log needs explicit recovery from a preserved copy" else "")

let scan_stream_offsets ?(allow_any_start = false) ?(compute_digest = true) ?on_digest ~fd ~start_lsn ~start_crc ~on_frame (m : Disk_meta.t) =
  try
    let size = (Unix.fstat fd).Unix.st_size in
    let boundary = Option.value ~default:size m.committed_bytes in
    if boundary < 8 || size < boundary then failwith "missing committed bytes";
    ignore (Unix.lseek fd 0 Unix.SEEK_SET);
    let r = make_reader fd in
    if Bytes.unsafe_to_string (read_bytes r 8) <> magic then failwith "invalid segment header";
    let offset = ref 8 and last = ref start_lsn and crc = ref start_crc and prev_epoch = ref 0L in
    let count = ref 0 and first_lsn = ref 0L and first_prev_crc = ref start_crc in
    let min_v = ref None and max_v = ref None and has_ret = ref false and has_dep = ref false and has_bv = ref false in
    let mat_rev = ref [] in
    while !offset < boundary do
      let entry_off = !offset in
      let any_prev = allow_any_start && !count = 0 in
      let f, payload_s, n = read_frame ~any_prev r (boundary - entry_off) !crc !prev_epoch m in
      if not any_prev && f.lsn <> Int64.succ !last then failwith "non-contiguous committed LSN";
      if !count = 0 then (first_lsn := f.lsn; first_prev_crc := f.prev_frame_crc);
      incr count;
      last := f.lsn; crc := f.chain_crc; prev_epoch := f.epoch; offset := entry_off + n;
      if Option.is_some f.valid_to_ms then has_bv := true;
      min_v := (match !min_v with None -> Some f.valid_from_ms | Some v -> Some (min v f.valid_from_ms));
      max_v := (match (!max_v, f.valid_to_ms) with
        | Some None, _ | _, None -> Some None
        | None, Some t -> Some (Some t)
        | Some (Some a), Some b -> Some (Some (max a b)));
      (match f.kind with Frame.Retract _ -> has_ret := true; has_dep := true | _ -> ());
      if f.refs <> [] then has_dep := true;
      (match on_digest with
       | Some g -> g (Digest.BLAKE256.to_hex (Digest.BLAKE256.string payload_s))
       | None -> if compute_digest then mat_rev := Digest.BLAKE256.to_hex (Digest.BLAKE256.string payload_s) :: !mat_rev);
      on_frame ~offset:entry_off ~len:n f
    done;
    let max_valid = match !max_v with Some (Some v) -> Some v | _ -> None in
    Ok {
      record_count = !count; first_lsn = !first_lsn; first_prev_crc = !first_prev_crc;
      last_lsn = !last; last_crc = !crc;
      end_offset = boundary; truncated_bytes = size - boundary;
      min_valid = !min_v; max_valid; has_retractions = !has_ret; has_dependencies = !has_dep;
      has_bounded_validity = !has_bv;
      digest = (match on_digest with Some _ -> "" | None -> if compute_digest then Crc.blake2b_256_hex (List.rev !mat_rev) else "");
    }
  with
  | Failure e -> recovery_error m e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let scan_stream ~fd ~start_lsn ~start_crc ~on_frame (m : Disk_meta.t) =
  scan_stream_offsets ~fd ~start_lsn ~start_crc ~on_frame:(fun ~offset:_ ~len:_ f -> on_frame f) m

let scan_from_offset ~fd ~offset ~boundary ~on_frame =
  ignore (Unix.lseek fd offset Unix.SEEK_SET);
  let r = make_reader ~buf_size:8192 fd and pos = ref offset in
  try
    while !pos < boundary do
      let rem = boundary - !pos in
      if rem < 8 then failwith "incomplete committed entry";
      read_exact_buf r r.scratch 0 4;
      let n = Int32.to_int (Bytes.get_int32_be r.scratch 0) in
      if n <= 0 || n > 16 * 1024 * 1024 || n + 8 > rem then failwith "invalid committed entry length";
      let total = n + 8 in
      if total > Bytes.length r.scratch then (
        let next = Bytes.create (max total (Bytes.length r.scratch * 2)) in
        Bytes.blit r.scratch 0 next 0 4; r.scratch <- next);
      read_exact_buf r r.scratch 4 (n + 4);
      let crc = Bytes.get_int32_be r.scratch (4 + n) in
      if Crc.crc32c_sub (Bytes.unsafe_to_string r.scratch) 0 (4 + n) <> crc then failwith "committed entry checksum mismatch";
      let f = match Frame.decode_record (Bytes.sub_string r.scratch 4 n) with Ok f -> f | Error e -> failwith e in
      pos := !pos + total;
      on_frame f
    done
  with Exit -> ()

let scan ~fd ~start_lsn ~start_crc (m : Disk_meta.t) =
  let frames_rev = ref [] in
  match scan_stream_offsets ~compute_digest:false ~fd ~start_lsn ~start_crc ~on_frame:(fun ~offset:_ ~len:_ f -> frames_rev := f :: !frames_rev) m with
  | Error _ as e -> e
  | Ok s ->
      Ok { frames = List.rev !frames_rev; end_offset = s.end_offset; last_lsn = s.last_lsn;
           last_crc = s.last_crc; truncated_bytes = s.truncated_bytes }

let recover ~fd m =
  match scan ~fd ~start_lsn:0L ~start_crc:0l m with
  | Error e -> Error e
  | Ok r when (m.Disk_meta.committed_bytes <> None && r.last_lsn <> m.committed_lsn) || r.last_lsn < m.committed_lsn ->
      Error "committed frontier mismatch"
  | Ok r ->
      if r.truncated_bytes > 0 then (Disk_io.ftruncate_fd fd r.end_offset; Disk_io.fsync_fd fd);
      Ok r

let checked = function Ok x -> x | Error e -> failwith e
let with_file path flags f = let fd = Unix.openfile path flags 0 in Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

let scan_files dir (m : Disk_meta.t) =
  let extents = match m.segments with [] -> [ m.committed_bytes ] | xs -> List.map Option.some xs in
  let last = ref 0L and crc = ref 0l in
  let results =
    List.mapi (fun i extent ->
        with_file (Filename.concat dir (Printf.sprintf "seg-%08d.rcl" (i + 1))) [ Unix.O_RDONLY ] (fun fd ->
            let r = checked (scan ~fd ~start_lsn:!last ~start_crc:!crc { m with committed_bytes = extent }) in
            last := r.last_lsn; crc := r.last_crc; r)) extents
  in
  if (m.committed_bytes <> None && !last <> m.committed_lsn) || !last < m.committed_lsn then
    failwith "committed frontier mismatch";
  results

type verify_segment_result = {
  v_count : int;
  v_first_lsn : int64;
  v_first_prev_crc : int32;
  v_last_lsn : int64;
  v_last_crc : int32;
  v_digests_buf : Buffer.t;
}

let hex_digits = "0123456789abcdef"

let append_digest_hex (buf : Buffer.t) (hex64 : bytes) (raw : Digest.BLAKE256.t) =
  for i = 0 to 31 do
    let v = Char.code (String.unsafe_get raw i) in
    Bytes.unsafe_set hex64 (i * 2) (String.unsafe_get hex_digits (v lsr 4));
    Bytes.unsafe_set hex64 ((i * 2) + 1) (String.unsafe_get hex_digits (v land 0x0f))
  done;
  Buffer.add_bytes buf hex64

let verify_segment_fast ~fd (m : Disk_meta.t) =
  try
    let size = (Unix.fstat fd).Unix.st_size in
    let boundary = Option.value ~default:size m.committed_bytes in
    if boundary < 8 || size < boundary then failwith "missing committed bytes";
    ignore (Unix.lseek fd 0 Unix.SEEK_SET);
    let r = make_reader fd in
    if Bytes.unsafe_to_string (read_bytes r 8) <> magic then failwith "invalid segment header";
    let offset = ref 8 and last = ref 0L and crc = ref 0l and prev_epoch = ref 0L in
    let count = ref 0 and first_lsn = ref 0L and first_prev_crc = ref 0l in
    let digests_buf = Buffer.create (max 64 ((boundary / 200) * 65)) and hex64 = Bytes.create 64 in
    while !offset < boundary do
      let rem = boundary - !offset in
      if rem < 8 then failwith "incomplete committed entry";
      read_exact_buf r r.scratch 0 4;
      let n = Int32.to_int (Bytes.get_int32_be r.scratch 0) in
      if n <= 0 || n > 16 * 1024 * 1024 || n + 8 > rem then failwith "invalid committed entry length";
      let total = n + 8 in
      if total > Bytes.length r.scratch then (
        let next = Bytes.create (max total (Bytes.length r.scratch * 2)) in
        Bytes.blit r.scratch 0 next 0 4; r.scratch <- next);
      read_exact_buf r r.scratch 4 (n + 4);
      let ecrc = Bytes.get_int32_be r.scratch (4 + n) in
      if Crc.crc32c_sub (Bytes.unsafe_to_string r.scratch) 0 (4 + n) <> ecrc then
        failwith "committed entry checksum mismatch";
      let any_prev = !count = 0 in
      let epoch, lsn, prev_fcrc, chain_crc =
        match Frame.verify_raw ~any_prev ~expected_prev_crc:!crc
                ~expected_lineage:m.lineage ~expected_stream:m.stream
                (Bytes.unsafe_to_string r.scratch) ~off:4 ~len:n with
        | Ok tup -> tup | Error e -> failwith e
      in
      let epoch_ok =
        if m.applied_raft_term > 0L then epoch >= max 1L !prev_epoch && epoch <= m.applied_raft_term
        else epoch = m.epoch
      in
      if not epoch_ok then failwith "committed frame identity mismatch";
      if not any_prev && lsn <> Int64.succ !last then failwith "non-contiguous committed LSN";
      if !count = 0 then (first_lsn := lsn; first_prev_crc := prev_fcrc)
      else Buffer.add_char digests_buf '\x1f';
      incr count; last := lsn; crc := chain_crc; prev_epoch := epoch; offset := !offset + total;
      append_digest_hex digests_buf hex64 (Digest.BLAKE256.subbytes r.scratch 4 n)
    done;
    Ok { v_count = !count; v_first_lsn = !first_lsn; v_first_prev_crc = !first_prev_crc;
         v_last_lsn = !last; v_last_crc = !crc; v_digests_buf = digests_buf }
  with
  | Failure e -> recovery_error m e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
