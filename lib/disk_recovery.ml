open Disk_io

type recovered = {
  frames : Frame.t list;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
}

let magic = "RCL1\000\001\000\000"

let read fd n =
  let b = Bytes.create n in
  if read_exact_fd fd b 0 n then b else failwith "short committed read"

let frame fd remaining previous prev_epoch (m : Disk_meta.t) =
  if remaining < 8 then failwith "incomplete committed entry";
  let prefix = read fd 4 in
  let n = Int32.to_int (Bytes.get_int32_be prefix 0) in
  if n <= 0 || n > 16 * 1024 * 1024 || n + 8 > remaining then
    failwith "invalid committed entry length";
  let payload = read fd n in
  let crc = Bytes.get_int32_be (read fd 4) 0 in
  if Crc.crc32c (Bytes.to_string prefix ^ Bytes.to_string payload) <> crc then
    failwith "committed entry checksum mismatch";
  let f =
    match Frame.decode_record (Bytes.to_string payload) with
    | Ok f -> f
    | Error e -> failwith e
  in
  let epoch_ok =
    if m.applied_raft_term > 0L then
      f.epoch >= max 1L prev_epoch && f.epoch <= m.applied_raft_term
    else f.epoch = m.epoch
  in
  if
    (not (Frame.verify ~expected_prev_crc:previous f))
    || f.lineage <> m.lineage || f.stream <> m.stream || not epoch_ok
  then failwith "committed frame identity mismatch";
  (f, n + 8)

let recovery_error (m : Disk_meta.t) e =
  Error
    ("Recovery refused; original committed bytes preserved: " ^ e
    ^
    if m.committed_bytes = None then
      "; legacy log needs explicit recovery from a preserved copy"
    else "")

let scan ~fd ~start_lsn ~start_crc (m : Disk_meta.t) =
  try
    let size = (Unix.fstat fd).Unix.st_size in
    let boundary = Option.value ~default:size m.committed_bytes in
    if boundary < 8 || size < boundary then failwith "missing committed bytes";
    ignore (Unix.lseek fd 0 Unix.SEEK_SET);
    if Bytes.to_string (read fd 8) <> magic then
      failwith "invalid segment header";
    let rec scan offset last crc prev_epoch acc =
      if offset = boundary then (last, crc, List.rev acc)
      else
        let f, n = frame fd (boundary - offset) crc prev_epoch m in
        if f.lsn <> Int64.succ last then failwith "non-contiguous committed LSN";
        scan (offset + n) f.lsn f.chain_crc f.epoch (f :: acc)
    in
    let last_lsn, last_crc, frames = scan 8 start_lsn start_crc 0L [] in
    Ok
      {
        frames;
        end_offset = boundary;
        last_lsn;
        last_crc;
        truncated_bytes = size - boundary;
      }
  with
  | Failure e -> recovery_error m e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let recover ~fd m =
  match scan ~fd ~start_lsn:0L ~start_crc:0l m with
  | Error e -> Error e
  | Ok r
    when (m.Disk_meta.committed_bytes <> None && r.last_lsn <> m.committed_lsn)
         || r.last_lsn < m.committed_lsn ->
      Error "committed frontier mismatch"
  | Ok r ->
      if r.truncated_bytes > 0 then (
        Disk_io.ftruncate_fd fd r.end_offset;
        Disk_io.fsync_fd fd);
      Ok r

let checked = function Ok x -> x | Error e -> failwith e

let with_file path flags f =
  let fd = Unix.openfile path flags 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

let scan_files dir (m : Disk_meta.t) =
  let extents =
    match m.segments with
    | [] -> [ m.committed_bytes ]
    | xs -> List.map Option.some xs
  in
  let last = ref 0L and crc = ref 0l in
  let results =
    List.mapi
      (fun i extent ->
        with_file
          (Filename.concat dir (Printf.sprintf "seg-%08d.rcl" (i + 1)))
          [ Unix.O_RDONLY ]
          (fun fd ->
            let r =
              checked
                (scan ~fd ~start_lsn:!last ~start_crc:!crc
                   { m with committed_bytes = extent })
            in
            last := r.last_lsn;
            crc := r.last_crc;
            r))
      extents
  in
  if
    (m.committed_bytes <> None && !last <> m.committed_lsn)
    || !last < m.committed_lsn
  then failwith "committed frontier mismatch";
  results
