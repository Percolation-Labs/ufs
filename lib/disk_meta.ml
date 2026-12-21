open Disk_io

type t = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  committed_bytes : int option;
  max_bytes : int option;
}

let meta_magic = "RCLM\000\002\000\000"
let legacy_magic = "RCLM\000\001\000\000"
let meta_tmp_filename = "meta.rcl.tmp"

let encode_meta (m : t) : bytes =
  if m.committed_lsn < 0L then invalid_arg "negative committed LSN";
  let committed_bytes =
    match m.committed_bytes with
    | Some n when n >= 8 -> n
    | _ -> invalid_arg "metadata publication requires committed extent"
  in
  let lin_len = String.length m.lineage in
  let str_len = String.length m.stream in
  let body_len = 8 + 4 + lin_len + 4 + str_len + 8 + 8 + 1 + 8 + 8 in
  let buf = Bytes.create (body_len + 4) in
  Bytes.blit_string meta_magic 0 buf 0 8;
  let pos = ref 8 in
  Bytes.set_int32_be buf !pos (Int32.of_int lin_len);
  pos := !pos + 4;
  Bytes.blit_string m.lineage 0 buf !pos lin_len;
  pos := !pos + lin_len;
  Bytes.set_int32_be buf !pos (Int32.of_int str_len);
  pos := !pos + 4;
  Bytes.blit_string m.stream 0 buf !pos str_len;
  pos := !pos + str_len;
  Bytes.set_int64_be buf !pos m.epoch;
  pos := !pos + 8;
  Bytes.set_int64_be buf !pos m.committed_lsn;
  pos := !pos + 8;
  (match m.max_bytes with
  | None ->
      Bytes.set_uint8 buf !pos 0;
      Bytes.set_int64_be buf (!pos + 1) 0L
  | Some mb ->
      Bytes.set_uint8 buf !pos 1;
      Bytes.set_int64_be buf (!pos + 1) (Int64.of_int mb));
  pos := !pos + 9;
  Bytes.set_int64_be buf !pos (Int64.of_int committed_bytes);
  let crc = Crc.crc32c (Bytes.sub_string buf 0 body_len) in
  Bytes.set_int32_be buf body_len crc;
  buf

let field_string buf body pos =
  if !pos + 4 > body then failwith "truncated metadata length";
  let n = Int32.to_int (Bytes.get_int32_be buf !pos) in
  pos := !pos + 4;
  if n < 0 || n > 65536 || !pos + n > body then
    failwith "invalid metadata string";
  let value = Bytes.sub_string buf !pos n in
  pos := !pos + n;
  value

let decode_values buf body modern =
  let pos = ref 8 in
  let lineage = field_string buf body pos in
  let stream = field_string buf body pos in
  if (!pos + 25 + if modern then 8 else 0) <> body then
    failwith "meta.rcl length mismatch";
  let epoch = Bytes.get_int64_be buf !pos
  and committed_lsn = Bytes.get_int64_be buf (!pos + 8) in
  let max_bytes =
    match Bytes.get_uint8 buf (!pos + 16) with
    | 0 -> None
    | 1 ->
        let n = Bytes.get_int64_be buf (!pos + 17) in
        if n < 0L || n > Int64.of_int max_int then failwith "invalid capacity";
        Some (Int64.to_int n)
    | _ -> failwith "invalid capacity tag"
  in
  let committed_bytes =
    if not modern then None
    else
      let n = Bytes.get_int64_be buf (!pos + 25) in
      if n < 8L || n > Int64.of_int max_int then
        failwith "invalid committed extent";
      Some (Int64.to_int n)
  in
  if committed_lsn < 0L then failwith "negative committed LSN";
  { lineage; stream; epoch; committed_lsn; committed_bytes; max_bytes }

let decode_meta buf =
  try
    let total = Bytes.length buf in
    if total < 45 then failwith "meta.rcl truncated";
    let magic = Bytes.sub_string buf 0 8 in
    if magic <> meta_magic && magic <> legacy_magic then
      failwith "meta.rcl invalid magic";
    let body = total - 4 in
    if Bytes.get_int32_be buf body <> Crc.crc32c (Bytes.sub_string buf 0 body)
    then failwith "meta.rcl checksum mismatch";
    Ok (decode_values buf body (magic = meta_magic))
  with Failure e -> Error e

let write_meta_atomic ~(dir : string) ~(meta_path : string) (m : t) :
    (unit, string) result =
  let tmp_path = Filename.concat dir meta_tmp_filename in
  try
    let encoded = encode_meta m in
    let fd =
      Unix.openfile tmp_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
    in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        write_all fd encoded 0 (Bytes.length encoded);
        fsync_fd fd);
    Unix.rename tmp_path meta_path;
    fsync_dir dir;
    Ok ()
  with
  | Invalid_argument e -> Error e
  | Unix.Unix_error (err, fn, _) ->
      (try Unix.unlink tmp_path with Unix.Unix_error _ -> ());
      Error
        (Printf.sprintf "write_meta_atomic(%s): %s" fn (Unix.error_message err))

let read_meta (meta_path : string) : (t, string) result =
  try
    let fd = Unix.openfile meta_path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        let st = Unix.fstat fd in
        if st.Unix.st_size > 1024 * 1024 then
          Error "meta.rcl unexpectedly large"
        else
          let buf = Bytes.create st.Unix.st_size in
          if not (read_exact_fd fd buf 0 st.Unix.st_size) then
            Error "meta.rcl short read"
          else decode_meta buf)
  with Unix.Unix_error (err, fn, _) ->
    Error (Printf.sprintf "read_meta(%s): %s" fn (Unix.error_message err))
