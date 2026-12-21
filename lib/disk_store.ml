(* Durable single-node on-disk record store (UFS-DURABLE-1 / UFS-COMMIT-1). *)

let segment_magic = "RCL1\000\001\000\000"
let meta_magic = "RCLM\000\001\000\000"
let header_len = 8
let max_record_bytes = 16 * 1024 * 1024
let default_stream = "default"
let segment_filename = "seg-00000001.rcl"
let meta_filename = "meta.rcl"
let meta_tmp_filename = "meta.rcl.tmp"

type receipt = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  rev : int64;
  commit_ts_ms : int64;
  deduplicated : bool;
}

type append_input = {
  request_id : string;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : Frame.kind;
  refs : Frame.ref_edge list;
  payload : string;
}

type append_outcome =
  | Committed of receipt
  | Rejected of string
  | Unresolved of { request_id : string; reason : string }

type recovery_report = {
  recovered_records : int;
  recovered_lsn : int64;
  truncated_bytes : int;
  valid_end_offset : int;
}

type stats = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  record_count : int;
  disk_bytes : int;
  truncated_bytes_on_open : int;
  segment_path : string;
}

type key_summary = {
  entity_type : string;
  key : string;
  latest_rev : int64;
  latest_lsn : int64;
}

type meta = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  max_bytes : int option;
}

type t = {
  dir : string;
  meta_path : string;
  segment_path : string;
  lineage : string;
  stream : string;
  epoch : int64;
  max_bytes : int option;
  seg_fd : Unix.file_descr;
  mutable closed : bool;
  mutable committed_lsn : int64;
  mutable last_chain_crc : int32;
  mutable disk_bytes : int;
  recovery : recovery_report;
  frames : Frame.t Dynarray.t;
  keydir : (string, Frame.t) Hashtbl.t;
  lsn_index : (int64, Frame.t) Hashtbl.t;
  retracts_by_target : (int64, Frame.t list) Hashtbl.t;
  retry_table : (string, string * receipt) Hashtbl.t;
}

(* --- Low-level EINTR-safe POSIX I/O helpers --- *)

let rec write_all (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) : unit =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let rec fsync_fd (fd : Unix.file_descr) : unit =
  try Unix.fsync fd
  with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let rec ftruncate_fd (fd : Unix.file_descr) (size : int) : unit =
  try Unix.ftruncate fd size
  with Unix.Unix_error (Unix.EINTR, _, _) -> ftruncate_fd fd size

let read_exact_fd (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) : bool =
  let rec loop pos rem =
    if rem = 0 then true
    else
      match Unix.read fd buf pos rem with
      | 0 -> false
      | n -> loop (pos + n) (rem - n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos rem
  in
  loop ofs len

let fsync_dir (dir : string) : unit =
  try
    let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () -> fsync_fd fd)
  with Unix.Unix_error _ -> ()

let file_exists (path : string) : bool =
  try
    ignore (Unix.stat path);
    true
  with Unix.Unix_error (Unix.ENOENT, _, _) -> false

let rec mkdir_p (dir : string) : (unit, string) result =
  if dir = "" || dir = "." || dir = "/" then Ok ()
  else
    match Unix.stat dir with
    | st ->
        if st.Unix.st_kind = Unix.S_DIR then Ok ()
        else Error (Printf.sprintf "path exists and is not a directory: %s" dir)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> (
        let parent = Filename.dirname dir in
        let parent_res = if parent = dir then Ok () else mkdir_p parent in
        match parent_res with
        | Error _ as e -> e
        | Ok () -> (
            try
              Unix.mkdir dir 0o755;
              Ok ()
            with
            | Unix.Unix_error (Unix.EEXIST, _, _) -> (
                match Unix.stat dir with
                | st when st.Unix.st_kind = Unix.S_DIR -> Ok ()
                | _ -> Error (Printf.sprintf "path exists and is not a directory: %s" dir)
                | exception Unix.Unix_error (err, fn, _) ->
                    Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err)))
            | Unix.Unix_error (err, fn, _) ->
                Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))))
    | exception Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))

(* --- Buffered sequential file reader --- *)

module Reader = struct
  type t = {
    fd : Unix.file_descr;
    buf : bytes;
    mutable pos : int;
    mutable len : int;
  }

  let create ?(cap = 65536) (fd : Unix.file_descr) : t =
    { fd; buf = Bytes.create cap; pos = 0; len = 0 }

  let rec refill (r : t) : int =
    match Unix.read r.fd r.buf 0 (Bytes.length r.buf) with
    | n ->
        r.pos <- 0;
        r.len <- n;
        n
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> refill r

  let read_exact (r : t) (dst : bytes) (dst_ofs : int) (count : int) : bool =
    let rec loop ofs rem =
      if rem = 0 then true
      else
        let avail = r.len - r.pos in
        if avail > 0 then (
          let take = Int.min avail rem in
          Bytes.blit r.buf r.pos dst ofs take;
          r.pos <- r.pos + take;
          loop (ofs + take) (rem - take))
        else
          match refill r with
          | 0 -> false
          | _ -> loop ofs rem
    in
    loop dst_ofs count
end

(* --- Lineage UUID generation (16 random bytes as 32 hex chars) --- *)

let hex_of_bytes (b : bytes) : string =
  let len = Bytes.length b in
  let out = Bytes.create (len * 2) in
  let hex = "0123456789abcdef" in
  for i = 0 to len - 1 do
    let v = Char.code (Bytes.get b i) in
    Bytes.set out (i * 2) hex.[v lsr 4];
    Bytes.set out ((i * 2) + 1) hex.[v land 0x0f]
  done;
  Bytes.unsafe_to_string out

let generate_lineage () : string =
  let buf = Bytes.create 16 in
  let filled =
    try
      let fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () -> read_exact_fd fd buf 0 16)
    with Unix.Unix_error _ -> false
  in
  if filled then hex_of_bytes buf
  else
    let st = Random.State.make_self_init () in
    let seed =
      Printf.sprintf "%f:%d:%Ld:%Ld"
        (Unix.gettimeofday ()) (Unix.getpid ())
        (Random.State.int64 st Int64.max_int)
        (Random.State.int64 st Int64.max_int)
    in
    String.sub (Digest.BLAKE256.to_hex (Digest.BLAKE256.string seed)) 0 32

(* --- Atomic meta.rcl codec and persistence --- *)

let encode_meta (m : meta) : bytes =
  let lin_len = String.length m.lineage in
  let str_len = String.length m.stream in
  let body_len = 8 + 4 + lin_len + 4 + str_len + 8 + 8 + 1 + 8 in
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
  let crc = Crc.crc32c (Bytes.sub_string buf 0 body_len) in
  Bytes.set_int32_be buf body_len crc;
  buf

let decode_meta (buf : bytes) : (meta, string) result =
  let total = Bytes.length buf in
  if total < 8 + 4 + 4 + 8 + 8 + 1 + 8 + 4 then
    Error "meta.rcl truncated"
  else if Bytes.sub_string buf 0 8 <> meta_magic then
    Error "meta.rcl invalid magic header"
  else
    let body_len = total - 4 in
    let stored_crc = Bytes.get_int32_be buf body_len in
    let actual_crc = Crc.crc32c (Bytes.sub_string buf 0 body_len) in
    if stored_crc <> actual_crc then
      Error "meta.rcl CRC32C mismatch"
    else
      let pos = ref 8 in
      let raw_lin_len = Bytes.get_int32_be buf !pos in
      pos := !pos + 4;
      if Int32.compare raw_lin_len 0l < 0 || Int32.compare raw_lin_len 65536l > 0 then
        Error "meta.rcl invalid lineage length"
      else
        let lin_len = Int32.to_int raw_lin_len in
        if !pos + lin_len + 4 > body_len then
          Error "meta.rcl truncated lineage"
        else
          let lineage = Bytes.sub_string buf !pos lin_len in
          pos := !pos + lin_len;
          let raw_str_len = Bytes.get_int32_be buf !pos in
          pos := !pos + 4;
          if Int32.compare raw_str_len 0l < 0 || Int32.compare raw_str_len 65536l > 0 then
            Error "meta.rcl invalid stream length"
          else
            let str_len = Int32.to_int raw_str_len in
            if !pos + str_len + 8 + 8 + 1 + 8 <> body_len then
              Error "meta.rcl length mismatch"
            else
              let stream = Bytes.sub_string buf !pos str_len in
              pos := !pos + str_len;
              let epoch = Bytes.get_int64_be buf !pos in
              pos := !pos + 8;
              let committed_lsn = Bytes.get_int64_be buf !pos in
              pos := !pos + 8;
              let has_mb = Bytes.get_uint8 buf !pos in
              let mb_val = Bytes.get_int64_be buf (!pos + 1) in
              let max_bytes_res =
                match has_mb with
                | 0 -> Ok None
                | 1 ->
                    if Int64.compare mb_val 0L < 0 then
                      Error "meta.rcl negative max_bytes"
                    else
                      Ok (Some (Int64.to_int mb_val))
                | _ -> Error "meta.rcl invalid max_bytes tag"
              in
              match max_bytes_res with
              | Error _ as e -> e
              | Ok max_bytes ->
                  Ok { lineage; stream; epoch; committed_lsn; max_bytes }

let write_meta_atomic ~(dir : string) ~(meta_path : string) (m : meta) : (unit, string) result =
  let tmp_path = Filename.concat dir meta_tmp_filename in
  let encoded = encode_meta m in
  try
    let fd = Unix.openfile tmp_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        write_all fd encoded 0 (Bytes.length encoded);
        fsync_fd fd);
    Unix.rename tmp_path meta_path;
    fsync_dir dir;
    Ok ()
  with Unix.Unix_error (err, fn, _) ->
    (try Unix.unlink tmp_path with Unix.Unix_error _ -> ());
    Error (Printf.sprintf "write_meta_atomic(%s): %s" fn (Unix.error_message err))

let read_meta (meta_path : string) : (meta, string) result =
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
          else
            decode_meta buf)
  with Unix.Unix_error (err, fn, _) ->
    Error (Printf.sprintf "read_meta(%s): %s" fn (Unix.error_message err))

(* --- Frame indexing helper --- *)

let payload_digest_of_frame (f : Frame.t) : string =
  Frame.payload_digest
    ~valid_from_ms:f.Frame.valid_from_ms
    ~valid_to_ms:f.Frame.valid_to_ms
    ~entity_type:f.Frame.entity_type
    ~key:f.Frame.key
    ~kind:f.Frame.kind
    ~refs:f.Frame.refs
    ~payload:f.Frame.payload

let receipt_of_frame (f : Frame.t) : receipt =
  {
    lineage = f.Frame.lineage;
    stream = f.Frame.stream;
    epoch = f.Frame.epoch;
    lsn = f.Frame.lsn;
    rev = f.Frame.rev;
    commit_ts_ms = f.Frame.commit_ts_ms;
    deduplicated = false;
  }

let index_committed_frame
    ~stream
    ~frames
    ~keydir
    ~lsn_index
    ~retracts_by_target
    ~retry_table
    (f : Frame.t)
    (pdigest : string)
    (rcpt : receipt) : unit =
  Dynarray.add_last frames f;
  let ckey = Frame.composite_key ~stream ~entity_type:f.Frame.entity_type ~key:f.Frame.key in
  Hashtbl.replace keydir ckey f;
  Hashtbl.replace lsn_index f.Frame.lsn f;
  (match f.Frame.kind with
  | Frame.Retract target_lsn ->
      let existing =
        match Hashtbl.find_opt retracts_by_target target_lsn with
        | Some xs -> xs
        | None -> []
      in
      Hashtbl.replace retracts_by_target target_lsn (f :: existing)
  | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ());
  if f.Frame.request_id <> "" then
    Hashtbl.replace retry_table f.Frame.request_id (pdigest, rcpt)

(* --- Store open & crash / torn-tail recovery --- *)

let open_store ~dir ?max_bytes ?stream () : (t, string) result =
  match max_bytes with
  | Some mb when mb < 0 -> Error "max_bytes must be non-negative"
  | _ -> (
      match mkdir_p dir with
      | Error _ as e -> e
      | Ok () -> (
          let meta_path = Filename.concat dir meta_filename in
          let segment_path = Filename.concat dir segment_filename in
          let meta_res =
            if file_exists meta_path then
              match read_meta meta_path with
              | Error _ as e -> e
              | Ok m -> (
                  match stream with
                  | Some s when not (String.equal s m.stream) ->
                      Error
                        (Printf.sprintf "stream mismatch: existing=%S requested=%S"
                           m.stream s)
                  | _ ->
                      let eff_max =
                        match max_bytes with Some _ as mb -> mb | None -> m.max_bytes
                      in
                      Ok ({ m with max_bytes = eff_max }, eff_max <> m.max_bytes))
            else
              let m =
                {
                  lineage = generate_lineage ();
                  stream = Option.value stream ~default:default_stream;
                  epoch = 1L;
                  committed_lsn = 0L;
                  max_bytes;
                }
              in
              match write_meta_atomic ~dir ~meta_path m with
              | Error _ as e -> e
              | Ok () -> Ok (m, false)
          in
          match meta_res with
          | Error _ as e -> e
          | Ok (m, meta_changed) -> (
              try
                let seg_fd =
                  Unix.openfile segment_path [ Unix.O_RDWR; Unix.O_CREAT ] 0o644
                in
                let close_on_err () =
                  try Unix.close seg_fd with Unix.Unix_error _ -> ()
                in
                let file_size = (Unix.fstat seg_fd).Unix.st_size in
                let frames = Dynarray.create () in
                let keydir = Hashtbl.create 256 in
                let lsn_index = Hashtbl.create 256 in
                let retracts_by_target = Hashtbl.create 32 in
                let retry_table = Hashtbl.create 256 in
                let valid_end_offset = ref header_len in
                let prev_crc = ref 0l in
                let last_lsn = ref 0L in
                let init_or_scan_res =
                  if file_size = 0 then (
                    ignore (Unix.lseek seg_fd 0 Unix.SEEK_SET);
                    write_all seg_fd (Bytes.of_string segment_magic) 0 header_len;
                    fsync_fd seg_fd;
                    fsync_dir dir;
                    Ok 0)
                  else if file_size < header_len then (
                    if m.committed_lsn = 0L then (
                      ignore (Unix.lseek seg_fd 0 Unix.SEEK_SET);
                      write_all seg_fd (Bytes.of_string segment_magic) 0 header_len;
                      ftruncate_fd seg_fd header_len;
                      fsync_fd seg_fd;
                      Ok file_size)
                    else
                      Error "corrupt segment: header truncated below 8 bytes")
                  else (
                    ignore (Unix.lseek seg_fd 0 Unix.SEEK_SET);
                    let r = Reader.create seg_fd in
                    let hdr = Bytes.create header_len in
                    if
                      (not (Reader.read_exact r hdr 0 header_len))
                      || not (String.equal (Bytes.unsafe_to_string hdr) segment_magic)
                    then
                      Error "invalid segment magic header"
                    else
                      let len_buf = Bytes.create 4 in
                      let crc_buf = Bytes.create 4 in
                      let max_len_i32 = Int32.of_int max_record_bytes in
                      let rec scan () =
                        let remaining = file_size - !valid_end_offset in
                        if remaining < 4 then ()
                        else if not (Reader.read_exact r len_buf 0 4) then ()
                        else
                          let raw_len = Bytes.get_int32_be len_buf 0 in
                          if
                            Int32.compare raw_len 0l <= 0
                            || Int32.compare raw_len max_len_i32 > 0
                          then ()
                          else
                            let rec_len = Int32.to_int raw_len in
                            if remaining < 4 + rec_len + 4 then ()
                            else
                              let entry_buf = Bytes.create (4 + rec_len) in
                              Bytes.blit len_buf 0 entry_buf 0 4;
                              if not (Reader.read_exact r entry_buf 4 rec_len) then ()
                              else if not (Reader.read_exact r crc_buf 0 4) then ()
                              else
                                let stored_crc = Bytes.get_int32_be crc_buf 0 in
                                let computed_crc =
                                  Crc.crc32c (Bytes.unsafe_to_string entry_buf)
                                in
                                if stored_crc <> computed_crc then ()
                                else
                                  let rec_bytes = Bytes.sub_string entry_buf 4 rec_len in
                                  match Frame.decode_record rec_bytes with
                                  | Error _ -> ()
                                  | Ok frame ->
                                      if
                                        (not
                                           (Frame.verify ~expected_prev_crc:!prev_crc
                                              frame))
                                        || Int64.compare frame.Frame.lsn !last_lsn <= 0
                                        || not
                                             (String.equal frame.Frame.lineage m.lineage)
                                        || not (String.equal frame.Frame.stream m.stream)
                                      then ()
                                      else (
                                        valid_end_offset :=
                                          !valid_end_offset + 8 + rec_len;
                                        prev_crc := frame.Frame.chain_crc;
                                        last_lsn := frame.Frame.lsn;
                                        let pdigest = payload_digest_of_frame frame in
                                        let rcpt = receipt_of_frame frame in
                                        index_committed_frame
                                          ~stream:m.stream ~frames ~keydir ~lsn_index
                                          ~retracts_by_target ~retry_table frame pdigest
                                          rcpt;
                                        scan ())
                      in
                      scan ();
                      let truncated = file_size - !valid_end_offset in
                      if truncated > 0 then (
                        ftruncate_fd seg_fd !valid_end_offset;
                        fsync_fd seg_fd);
                      ignore (Unix.lseek seg_fd !valid_end_offset Unix.SEEK_SET);
                      Ok truncated)
                in
                match init_or_scan_res with
                | Error msg ->
                    close_on_err ();
                    Error msg
                | Ok truncated_bytes -> (
                    let needs_meta_sync =
                      meta_changed || !last_lsn <> m.committed_lsn
                    in
                    let meta_sync_res =
                      if needs_meta_sync then
                        write_meta_atomic ~dir ~meta_path
                          { m with committed_lsn = !last_lsn }
                      else Ok ()
                    in
                    match meta_sync_res with
                    | Error msg ->
                        close_on_err ();
                        Error msg
                    | Ok () ->
                        let recovery =
                          {
                            recovered_records = Dynarray.length frames;
                            recovered_lsn = !last_lsn;
                            truncated_bytes;
                            valid_end_offset = !valid_end_offset;
                          }
                        in
                        Ok
                          {
                            dir;
                            meta_path;
                            segment_path;
                            lineage = m.lineage;
                            stream = m.stream;
                            epoch = m.epoch;
                            max_bytes = m.max_bytes;
                            seg_fd;
                            closed = false;
                            committed_lsn = !last_lsn;
                            last_chain_crc = !prev_crc;
                            disk_bytes = !valid_end_offset;
                            recovery;
                            frames;
                            keydir;
                            lsn_index;
                            retracts_by_target;
                            retry_table;
                          })
              with Unix.Unix_error (err, fn, _) ->
                Error (Printf.sprintf "open_store(%s): %s" fn (Unix.error_message err)))))

(* --- Durable single & batched appends --- *)

type planned_slot =
  | Existing_dedup of receipt
  | Fixed_reject of string
  | Staged_new of { request_id : string; receipt : receipt }
  | Staged_dedup of { request_id : string; receipt : receipt }

type staged_entry = {
  frame : Frame.t;
  rec_bytes : string;
  pdigest : string;
  receipt : receipt;
}

let append_batch (t : t) (inputs : append_input list) : append_outcome list =
  match inputs with
  | [] -> []
  | _ ->
      if t.closed then
        List.map (fun _ -> Rejected "store_closed") inputs
      else
        let stage_lsn = ref t.committed_lsn in
        let stage_crc = ref t.last_chain_crc in
        let stage_keydir : (string, Frame.t) Hashtbl.t = Hashtbl.create 16 in
        let stage_retry : (string, string * receipt) Hashtbl.t = Hashtbl.create 16 in
        let staged_rev : staged_entry list ref = ref [] in
        let total_new_bytes = ref 0 in
        let plan_one (inp : append_input) : planned_slot =
          let pdigest =
            Frame.payload_digest
              ~valid_from_ms:inp.valid_from_ms
              ~valid_to_ms:inp.valid_to_ms
              ~entity_type:inp.entity_type
              ~key:inp.key
              ~kind:inp.kind
              ~refs:inp.refs
              ~payload:inp.payload
          in
          let check_existing =
            if inp.request_id = "" then None
            else Hashtbl.find_opt t.retry_table inp.request_id
          in
          match check_existing with
          | Some (orig_digest, orig_rcpt) ->
              if String.equal orig_digest pdigest then
                Existing_dedup { orig_rcpt with deduplicated = true }
              else
                Fixed_reject "request_id payload conflict"
          | None -> (
              let check_staged =
                if inp.request_id = "" then None
                else Hashtbl.find_opt stage_retry inp.request_id
              in
              match check_staged with
              | Some (orig_digest, orig_rcpt) ->
                  if String.equal orig_digest pdigest then
                    Staged_dedup
                      {
                        request_id = inp.request_id;
                        receipt = { orig_rcpt with deduplicated = true };
                      }
                  else
                    Fixed_reject "request_id payload conflict"
              | None ->
                  let ckey =
                    Frame.composite_key
                      ~stream:t.stream ~entity_type:inp.entity_type ~key:inp.key
                  in
                  let prev_frame =
                    match Hashtbl.find_opt stage_keydir ckey with
                    | Some _ as found -> found
                    | None -> Hashtbl.find_opt t.keydir ckey
                  in
                  let prev_key_lsn, rev =
                    match prev_frame with
                    | None -> (None, 1L)
                    | Some pf -> (Some pf.Frame.lsn, Int64.succ pf.Frame.rev)
                  in
                  let next_lsn = Int64.succ !stage_lsn in
                  let frame =
                    Frame.make
                      ~lineage:t.lineage
                      ~stream:t.stream
                      ~epoch:t.epoch
                      ~lsn:next_lsn
                      ~request_id:inp.request_id
                      ~prev_key_lsn
                      ~rev
                      ~commit_ts_ms:inp.commit_ts_ms
                      ~valid_from_ms:inp.valid_from_ms
                      ?valid_to_ms:inp.valid_to_ms
                      ~entity_type:inp.entity_type
                      ~key:inp.key
                      ~kind:inp.kind
                      ~refs:inp.refs
                      ~prev_frame_crc:!stage_crc
                      inp.payload
                  in
                  let rec_bytes = Frame.encode_record frame in
                  let rec_len = String.length rec_bytes in
                  if rec_len = 0 || rec_len > max_record_bytes then
                    Fixed_reject "record_too_large"
                  else (
                    stage_lsn := next_lsn;
                    stage_crc := frame.Frame.chain_crc;
                    Hashtbl.replace stage_keydir ckey frame;
                    let rcpt =
                      {
                        lineage = t.lineage;
                        stream = t.stream;
                        epoch = t.epoch;
                        lsn = next_lsn;
                        rev;
                        commit_ts_ms = inp.commit_ts_ms;
                        deduplicated = false;
                      }
                    in
                    if inp.request_id <> "" then
                      Hashtbl.replace stage_retry inp.request_id (pdigest, rcpt);
                    staged_rev :=
                      { frame; rec_bytes; pdigest; receipt = rcpt } :: !staged_rev;
                    total_new_bytes := !total_new_bytes + 8 + rec_len;
                    Staged_new { request_id = inp.request_id; receipt = rcpt }))
        in
        let planned = List.map plan_one inputs in
        let staged = List.rev !staged_rev in
        match staged with
        | [] ->
            List.map
              (function
                | Existing_dedup r -> Committed r
                | Fixed_reject msg -> Rejected msg
                | Staged_new { receipt; _ } | Staged_dedup { receipt; _ } ->
                    Committed receipt)
              planned
        | _ -> (
            let needed = !total_new_bytes in
            let exceeds_capacity =
              match t.max_bytes with
              | None -> false
              | Some limit -> t.disk_bytes + needed > limit
            in
            if exceeds_capacity then
              List.map
                (function
                  | Existing_dedup r -> Committed r
                  | Fixed_reject msg -> Rejected msg
                  | Staged_new _ | Staged_dedup _ -> Rejected "storage_full")
                planned
            else
              let buf = Bytes.create needed in
              let pos = ref 0 in
              List.iter
                (fun entry ->
                  let rec_len = String.length entry.rec_bytes in
                  let start = !pos in
                  Bytes.set_int32_be buf start (Int32.of_int rec_len);
                  Bytes.blit_string entry.rec_bytes 0 buf (start + 4) rec_len;
                  let crc_input = Bytes.sub_string buf start (4 + rec_len) in
                  let entry_crc = Crc.crc32c crc_input in
                  Bytes.set_int32_be buf (start + 4 + rec_len) entry_crc;
                  pos := start + 8 + rec_len)
                staged;
              let prev_offset = t.disk_bytes in
              let io_res =
                try
                  ignore (Unix.lseek t.seg_fd prev_offset Unix.SEEK_SET);
                  write_all t.seg_fd buf 0 needed;
                  fsync_fd t.seg_fd;
                  Ok ()
                with Unix.Unix_error (err, fn, _) ->
                  (try
                     ftruncate_fd t.seg_fd prev_offset;
                     ignore (Unix.lseek t.seg_fd prev_offset Unix.SEEK_SET)
                   with Unix.Unix_error _ -> ());
                  Error (Printf.sprintf "%s: %s" fn (Unix.error_message err))
              in
              match io_res with
              | Error reason ->
                  List.map
                    (function
                      | Existing_dedup r -> Committed r
                      | Fixed_reject msg -> Rejected msg
                      | Staged_new { request_id; _ } | Staged_dedup { request_id; _ } ->
                          Unresolved { request_id; reason })
                    planned
              | Ok () ->
                  (* Durability boundary crossed: publish to in-memory state. *)
                  List.iter
                    (fun entry ->
                      t.committed_lsn <- entry.frame.Frame.lsn;
                      t.last_chain_crc <- entry.frame.Frame.chain_crc;
                      index_committed_frame
                        ~stream:t.stream
                        ~frames:t.frames
                        ~keydir:t.keydir
                        ~lsn_index:t.lsn_index
                        ~retracts_by_target:t.retracts_by_target
                        ~retry_table:t.retry_table
                        entry.frame entry.pdigest entry.receipt)
                    staged;
                  t.disk_bytes <- prev_offset + needed;
                  List.map
                    (function
                      | Existing_dedup r
                      | Staged_new { receipt = r; _ }
                      | Staged_dedup { receipt = r; _ } ->
                          Committed r
                      | Fixed_reject msg -> Rejected msg)
                    planned)

let append (t : t) (inp : append_input) : append_outcome =
  match append_batch t [ inp ] with
  | [ outcome ] -> outcome
  | _ -> Rejected "internal_error"

(* --- Read & Integrity APIs --- *)

let get_key (t : t) ~entity_type ~key : Frame.t option =
  let ckey = Frame.composite_key ~stream:t.stream ~entity_type ~key in
  Hashtbl.find_opt t.keydir ckey

let history_walk (t : t) ~entity_type ~key ~limit : Frame.t list =
  if limit <= 0 then []
  else
    match get_key t ~entity_type ~key with
    | None -> []
    | Some head ->
        let rec walk acc rem (f : Frame.t) =
          let acc = f :: acc in
          let rem = rem - 1 in
          if rem <= 0 then List.rev acc
          else
            match f.Frame.prev_key_lsn with
            | None -> List.rev acc
            | Some prev_lsn -> (
                match Hashtbl.find_opt t.lsn_index prev_lsn with
                | None -> List.rev acc
                | Some prev_f -> walk acc rem prev_f)
        in
        walk [] limit head

let key_frames (t : t) ~entity_type ~key : Frame.t list =
  let ckey = Frame.composite_key ~stream:t.stream ~entity_type ~key in
  match Hashtbl.find_opt t.keydir ckey with
  | None -> []
  | Some head ->
      let seen = Hashtbl.create 16 in
      let queue = Queue.create () in
      let enqueue (f : Frame.t) =
        if not (Hashtbl.mem seen f.Frame.lsn) then (
          Hashtbl.replace seen f.Frame.lsn f;
          Queue.add f queue)
      in
      let rec walk_prev (f : Frame.t) =
        enqueue f;
        match f.Frame.prev_key_lsn with
        | None -> ()
        | Some prev_lsn -> (
            match Hashtbl.find_opt t.lsn_index prev_lsn with
            | None -> ()
            | Some prev_f -> walk_prev prev_f)
      in
      walk_prev head;
      while not (Queue.is_empty queue) do
        let cur = Queue.take queue in
        match Hashtbl.find_opt t.retracts_by_target cur.Frame.lsn with
        | None -> ()
        | Some retrs -> List.iter enqueue retrs
      done;
      Hashtbl.fold (fun _ f acc -> f :: acc) seen []
      |> List.sort (fun (a : Frame.t) (b : Frame.t) -> Int64.compare a.lsn b.lsn)

let list_keys ?entity_type ?prefix ?(limit = 100) (t : t) : key_summary list =
  if limit <= 0 then []
  else
    let matched =
      Hashtbl.fold
        (fun _ (f : Frame.t) acc ->
          let type_ok =
            match entity_type with
            | None -> true
            | Some et -> String.equal f.Frame.entity_type et
          in
          let prefix_ok =
            match prefix with
            | None | Some "" -> true
            | Some p -> String.starts_with ~prefix:p f.Frame.key
          in
          if type_ok && prefix_ok then
            {
              entity_type = f.Frame.entity_type;
              key = f.Frame.key;
              latest_rev = f.Frame.rev;
              latest_lsn = f.Frame.lsn;
            }
            :: acc
          else acc)
        t.keydir []
      |> List.sort (fun a b ->
             match String.compare a.entity_type b.entity_type with
             | 0 -> String.compare a.key b.key
             | c -> c)
    in
    let rec take n acc = function
      | [] -> List.rev acc
      | _ when n <= 0 -> List.rev acc
      | x :: xs -> take (n - 1) (x :: acc) xs
    in
    take limit [] matched

let committed_frames (t : t) : Frame.t list = Dynarray.to_list t.frames

let replay (t : t) ~after_lsn ~limit : Frame.t list =
  let n = Dynarray.length t.frames in
  if limit <= 0 || n = 0 then []
  else
    (* Binary search for the first frame with lsn > after_lsn. *)
    let rec bsearch lo hi =
      if lo >= hi then lo
      else
        let mid = lo + ((hi - lo) / 2) in
        let f = Dynarray.get t.frames mid in
        if Int64.compare f.Frame.lsn after_lsn <= 0 then bsearch (mid + 1) hi
        else bsearch lo mid
    in
    let start = bsearch 0 n in
    let stop = Int.min n (start + limit) in
    let rec collect idx acc =
      if idx < start then acc
      else collect (idx - 1) (Dynarray.get t.frames idx :: acc)
    in
    collect (stop - 1) []

let verify_disk (t : t) : (int * int64 * string, string) result =
  try
    let fd = Unix.openfile t.segment_path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        let file_size = (Unix.fstat fd).Unix.st_size in
        if file_size < header_len then
          Error
            (Printf.sprintf "segment too small (%d bytes < %d)" file_size header_len)
        else
          let r = Reader.create fd in
          let hdr = Bytes.create header_len in
          if
            (not (Reader.read_exact r hdr 0 header_len))
            || not (String.equal (Bytes.unsafe_to_string hdr) segment_magic)
          then
            Error "invalid segment magic header"
          else
            let len_buf = Bytes.create 4 in
            let crc_buf = Bytes.create 4 in
            let max_len_i32 = Int32.of_int max_record_bytes in
            let rec scan offset count prev_crc last_lsn parts_rev =
              if offset = file_size then
                let digest_hex = Crc.blake2b_256_hex (List.rev parts_rev) in
                Ok (count, last_lsn, digest_hex)
              else
                let remaining = file_size - offset in
                if remaining < 4 then
                  Error (Printf.sprintf "truncated length prefix at offset %d" offset)
                else if not (Reader.read_exact r len_buf 0 4) then
                  Error (Printf.sprintf "short read on length prefix at offset %d" offset)
                else
                  let raw_len = Bytes.get_int32_be len_buf 0 in
                  if
                    Int32.compare raw_len 0l <= 0
                    || Int32.compare raw_len max_len_i32 > 0
                  then
                    Error
                      (Printf.sprintf "invalid record length %ld at offset %d" raw_len
                         offset)
                  else
                    let rec_len = Int32.to_int raw_len in
                    if remaining < 4 + rec_len + 4 then
                      Error
                        (Printf.sprintf
                           "truncated record at offset %d (need %d bytes, have %d)"
                           offset (8 + rec_len) remaining)
                    else
                      let entry_buf = Bytes.create (4 + rec_len) in
                      Bytes.blit len_buf 0 entry_buf 0 4;
                      if not (Reader.read_exact r entry_buf 4 rec_len) then
                        Error
                          (Printf.sprintf "short read on record payload at offset %d"
                             offset)
                      else if not (Reader.read_exact r crc_buf 0 4) then
                        Error
                          (Printf.sprintf "short read on entry crc at offset %d" offset)
                      else
                        let stored_crc = Bytes.get_int32_be crc_buf 0 in
                        let computed_crc =
                          Crc.crc32c (Bytes.unsafe_to_string entry_buf)
                        in
                        if stored_crc <> computed_crc then
                          Error
                            (Printf.sprintf
                               "entry CRC32C mismatch at offset %d (stored=%08lx \
                                computed=%08lx)"
                               offset stored_crc computed_crc)
                        else
                          let rec_bytes = Bytes.sub_string entry_buf 4 rec_len in
                          match Frame.decode_record rec_bytes with
                          | Error msg ->
                              Error
                                (Printf.sprintf "decode_record error at offset %d: %s"
                                   offset msg)
                          | Ok frame ->
                              if not (Frame.verify ~expected_prev_crc:prev_crc frame) then
                                Error
                                  (Printf.sprintf
                                     "frame CRC chain verification failed at lsn %Ld"
                                     frame.Frame.lsn)
                              else if Int64.compare frame.Frame.lsn last_lsn <= 0 then
                                Error
                                  (Printf.sprintf "non-monotonic lsn %Ld after %Ld"
                                     frame.Frame.lsn last_lsn)
                              else if
                                not (String.equal frame.Frame.lineage t.lineage)
                              then
                                Error
                                  (Printf.sprintf "lineage mismatch at lsn %Ld"
                                     frame.Frame.lsn)
                              else if not (String.equal frame.Frame.stream t.stream) then
                                Error
                                  (Printf.sprintf "stream mismatch at lsn %Ld"
                                     frame.Frame.lsn)
                              else
                                scan
                                  (offset + 8 + rec_len)
                                  (count + 1)
                                  frame.Frame.chain_crc
                                  frame.Frame.lsn
                                  (Frame.digest_material frame :: parts_rev)
            in
            scan header_len 0 0l 0L [])
  with Unix.Unix_error (err, fn, _) ->
    Error (Printf.sprintf "verify_disk(%s): %s" fn (Unix.error_message err))

let recovery_report (t : t) : recovery_report = t.recovery

let stats (t : t) : stats =
  {
    lineage = t.lineage;
    stream = t.stream;
    epoch = t.epoch;
    committed_lsn = t.committed_lsn;
    record_count = Dynarray.length t.frames;
    disk_bytes = t.disk_bytes;
    truncated_bytes_on_open = t.recovery.truncated_bytes;
    segment_path = t.segment_path;
  }

let close (t : t) : unit =
  if not t.closed then (
    t.closed <- true;
    (try fsync_fd t.seg_fd with Unix.Unix_error _ -> ());
    (try Unix.close t.seg_fd with Unix.Unix_error _ -> ());
    ignore
      (write_meta_atomic ~dir:t.dir ~meta_path:t.meta_path
         {
           lineage = t.lineage;
           stream = t.stream;
           epoch = t.epoch;
           committed_lsn = t.committed_lsn;
           max_bytes = t.max_bytes;
         }))
