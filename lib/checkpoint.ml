(* Durable CRC32C-checked bitemporal checkpoints, retention-aware coverage
   reporting, and NDJSON relational export (UFS-VIEW-1). *)

type coverage =
  | Complete
  | Limited of { reason : string; min_retained_lsn : int64 }

type retention_policy = {
  min_retained_lsn : int64;
  omitted_lsns : int64 list;
}

type checkpoint = {
  lineage : string;
  stream : string;
  cursor_lsn : int64;
  projector_version : string;
  valid_at : int64 option;
  retraction_policy : Reconstruct.retraction_policy;
  canonical_hash : string;
  rows : Reconstruct.rel_row list;
}

let magic = "RCLC\000\001\000\000"
let ( let* ) = Result.bind

(* ------------------------------------------------------------------------- *)
(* Low-level EINTR-safe POSIX I/O helpers                                    *)
(* ------------------------------------------------------------------------- *)

let rec write_all (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) :
    unit =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let rec fsync_fd (fd : Unix.file_descr) : unit =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let fsync_dir (dir : string) : unit =
  let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> fsync_fd fd)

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
              fsync_dir parent;
              Ok ()
            with
            | Unix.Unix_error (Unix.EEXIST, _, _) -> (
                match Unix.stat dir with
                | st when st.Unix.st_kind = Unix.S_DIR -> Ok ()
                | _ ->
                    Error
                      (Printf.sprintf "path exists and is not a directory: %s"
                         dir)
                | exception Unix.Unix_error (err, fn, _) ->
                    Error
                      (Printf.sprintf "%s(%s): %s" fn dir
                         (Unix.error_message err)))
            | Unix.Unix_error (err, fn, _) ->
                Error
                  (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err)))
        )
    | exception Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))

let tmp_seq = ref 0

let atomic_write_file ~(path : string) (data : string) : (unit, string) result =
  let dir = Filename.dirname path in
  let* () = mkdir_p dir in
  incr tmp_seq;
  let tmp_path =
    Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !tmp_seq
  in
  try
    let fd =
      Unix.openfile tmp_path
        [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
        0o644
    in
    let closed = ref false in
    let cleanup () =
      if not !closed then (
        closed := true;
        try Unix.close fd with Unix.Unix_error _ -> ());
      try Unix.unlink tmp_path with Unix.Unix_error _ -> ()
    in
    try
      write_all fd (Bytes.unsafe_of_string data) 0 (String.length data);
      fsync_fd fd;
      closed := true;
      Unix.close fd;
      Unix.rename tmp_path path;
      fsync_dir dir;
      Ok ()
    with exn ->
      cleanup ();
      raise exn
  with Unix.Unix_error (err, fn, _) ->
    Error
      (Printf.sprintf "atomic_write_file(%s): %s: %s" path fn
         (Unix.error_message err))

let read_entire_file (path : string) : (string, string) result =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 8192 in
        let rec loop () =
          match Unix.read fd chunk 0 (Bytes.length chunk) with
          | 0 -> Buffer.contents buf
          | n ->
              Buffer.add_subbytes buf chunk 0 n;
              loop ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
        in
        Ok (loop ()))
  with Unix.Unix_error (err, fn, _) ->
    Error
      (Printf.sprintf "read_entire_file(%s): %s: %s" path fn
         (Unix.error_message err))

(* ------------------------------------------------------------------------- *)
(* Canonical binary codec with CRC32C integrity trailer                      *)
(* ------------------------------------------------------------------------- *)

let put_u8 buf v = Buffer.add_char buf (Char.chr (v land 0xFF))
let put_i32_be buf v = Buffer.add_int32_be buf v
let put_i64_be buf v = Buffer.add_int64_be buf v

let put_u32_len buf n =
  if n < 0 || Int64.of_int n > 0xFFFFFFFFL then
    invalid_arg (Printf.sprintf "Checkpoint: length out of u32 range: %d" n);
  Buffer.add_int32_be buf (Int32.of_int n)

let put_string buf s =
  put_u32_len buf (String.length s);
  Buffer.add_string buf s

let put_opt_i64 buf = function
  | None -> put_u8 buf 0
  | Some v ->
      put_u8 buf 1;
      put_i64_be buf v

let put_policy buf = function
  | Reconstruct.Reappear_earlier -> put_u8 buf 0
  | Reconstruct.Suppress -> put_u8 buf 1

let put_kind buf = function
  | Frame.Live -> put_u8 buf 0
  | Frame.Tombstone -> put_u8 buf 1
  | Frame.Retract target_lsn ->
      put_u8 buf 2;
      put_i64_be buf target_lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      put_u8 buf 3;
      put_i64_be buf (Int64.of_int size);
      put_string buf digest_hex;
      put_string buf reason

let put_ref_edge buf (e : Frame.ref_edge) =
  put_string buf e.edge_kind;
  put_string buf e.target_stream;
  put_string buf e.target_type;
  put_string buf e.target_key;
  put_opt_i64 buf e.target_rev

let put_refs buf (refs : Frame.ref_edge list) =
  put_u32_len buf (List.length refs);
  List.iter (put_ref_edge buf) refs

let put_row buf (r : Reconstruct.rel_row) =
  put_string buf r.stream;
  put_string buf r.entity_type;
  put_string buf r.key;
  put_i64_be buf r.epoch;
  put_i64_be buf r.rev;
  put_i64_be buf r.lsn;
  put_i64_be buf r.valid_from_ms;
  put_opt_i64 buf r.valid_to_ms;
  put_kind buf r.kind;
  put_string buf r.payload;
  put_refs buf r.refs

let encode_checkpoint (c : checkpoint) : string =
  let buf = Buffer.create 512 in
  Buffer.add_string buf magic;
  put_string buf c.lineage;
  put_string buf c.stream;
  put_i64_be buf c.cursor_lsn;
  put_string buf c.projector_version;
  put_opt_i64 buf c.valid_at;
  put_policy buf c.retraction_policy;
  put_string buf c.canonical_hash;
  put_u32_len buf (List.length c.rows);
  List.iter (put_row buf) c.rows;
  let body = Buffer.contents buf in
  let crc = Crc.crc32c body in
  put_i32_be buf crc;
  Buffer.contents buf

type reader = {
  data : string;
  len : int;
  mutable pos : int;
}

let read_bytes_exact r n =
  if n < 0 || n > r.len - r.pos then
    Error
      (Printf.sprintf
         "truncated checkpoint: needed %d bytes at offset %d (len %d)" n r.pos
         r.len)
  else
    let s = String.sub r.data r.pos n in
    r.pos <- r.pos + n;
    Ok s

let read_u8 r =
  if r.pos >= r.len then
    Error
      (Printf.sprintf "truncated checkpoint: needed 1 byte at offset %d" r.pos)
  else
    let b = Char.code r.data.[r.pos] in
    r.pos <- r.pos + 1;
    Ok b

let read_i32_be r =
  if 4 > r.len - r.pos then
    Error
      (Printf.sprintf "truncated checkpoint: needed 4 bytes at offset %d" r.pos)
  else
    let v = String.get_int32_be r.data r.pos in
    r.pos <- r.pos + 4;
    Ok v

let read_i64_be r =
  if 8 > r.len - r.pos then
    Error
      (Printf.sprintf "truncated checkpoint: needed 8 bytes at offset %d" r.pos)
  else
    let v = String.get_int64_be r.data r.pos in
    r.pos <- r.pos + 8;
    Ok v

let read_u32_len r =
  let* raw = read_i32_be r in
  match Int32.unsigned_to_int raw with
  | None -> Error "checkpoint u32 length overflows platform int"
  | Some n -> if n < 0 then Error "negative checkpoint length" else Ok n

let read_string r =
  let* n = read_u32_len r in
  read_bytes_exact r n

let read_opt_i64 r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok None
  | 1 ->
      let* v = read_i64_be r in
      Ok (Some v)
  | _ -> Error (Printf.sprintf "invalid option tag %d" tag)

let read_policy r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Reconstruct.Reappear_earlier
  | 1 -> Ok Reconstruct.Suppress
  | _ -> Error (Printf.sprintf "invalid retraction_policy tag %d" tag)

let read_kind r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Frame.Live
  | 1 -> Ok Frame.Tombstone
  | 2 ->
      let* target_lsn = read_i64_be r in
      Ok (Frame.Retract target_lsn)
  | 3 ->
      let* size64 = read_i64_be r in
      if size64 < 0L || size64 > Int64.of_int max_int then
        Error (Printf.sprintf "invalid omitted size %Ld" size64)
      else
        let* digest_hex = read_string r in
        let* reason = read_string r in
        Ok (Frame.Omitted { size = Int64.to_int size64; digest_hex; reason })
  | _ -> Error (Printf.sprintf "invalid kind tag %d" tag)

let read_ref_edge r =
  let* edge_kind = read_string r in
  let* target_stream = read_string r in
  let* target_type = read_string r in
  let* target_key = read_string r in
  let* target_rev = read_opt_i64 r in
  Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }

let read_refs r =
  let* count = read_u32_len r in
  if count > (r.len - r.pos) / 17 then
    Error
      (Printf.sprintf "invalid ref count %d for remaining %d bytes" count
         (r.len - r.pos))
  else
    let rec loop acc rem =
      if rem = 0 then Ok (List.rev acc)
      else
        let* edge = read_ref_edge r in
        loop (edge :: acc) (rem - 1)
    in
    loop [] count

let read_row r =
  let* stream = read_string r in
  let* entity_type = read_string r in
  let* key = read_string r in
  let* epoch = read_i64_be r in
  let* rev = read_i64_be r in
  let* lsn = read_i64_be r in
  let* valid_from_ms = read_i64_be r in
  let* valid_to_ms = read_opt_i64 r in
  let* kind = read_kind r in
  let* payload = read_string r in
  let* refs = read_refs r in
  Ok
    {
      Reconstruct.stream;
      entity_type;
      key;
      epoch;
      rev;
      lsn;
      valid_from_ms;
      valid_to_ms;
      kind;
      payload;
      refs;
    }

let decode_checkpoint (raw : string) : (checkpoint, string) result =
  let total_len = String.length raw in
  let min_len = String.length magic + 4 in
  if total_len < min_len then
    Error (Printf.sprintf "checkpoint too short (%d bytes)" total_len)
  else
    let body_len = total_len - 4 in
    let body = String.sub raw 0 body_len in
    let stored_crc = String.get_int32_be raw body_len in
    let computed_crc = Crc.crc32c body in
    if stored_crc <> computed_crc then
      Error
        (Printf.sprintf "checkpoint CRC32C mismatch: stored=%08lx computed=%08lx"
           stored_crc computed_crc)
    else
      let r = { data = body; len = body_len; pos = 0 } in
      let* hdr = read_bytes_exact r (String.length magic) in
      if hdr <> magic then
        Error "invalid checkpoint magic or unsupported version"
      else
        let* lineage = read_string r in
        let* stream = read_string r in
        let* cursor_lsn = read_i64_be r in
        let* projector_version = read_string r in
        let* valid_at = read_opt_i64 r in
        let* retraction_policy = read_policy r in
        let* canonical_hash = read_string r in
        let* row_count = read_u32_len r in
        (* Each rel_row requires at least 54 bytes in binary encoding. *)
        if row_count > (r.len - r.pos) / 54 then
          Error
            (Printf.sprintf "invalid row count %d for remaining %d bytes"
               row_count (r.len - r.pos))
        else
          let rec read_rows acc rem =
            if rem = 0 then Ok (List.rev acc)
            else
              let* row = read_row r in
              read_rows (row :: acc) (rem - 1)
          in
          let* rows = read_rows [] row_count in
          if r.pos <> r.len then
            Error
              (Printf.sprintf "trailing bytes in checkpoint: %d unread"
                 (r.len - r.pos))
          else
            Ok
              {
                lineage;
                stream;
                cursor_lsn;
                projector_version;
                valid_at;
                retraction_policy;
                canonical_hash;
                rows;
              }

(* ------------------------------------------------------------------------- *)
(* Persistence API                                                           *)
(* ------------------------------------------------------------------------- *)

let checkpoints_dir ~dir = Filename.concat dir "checkpoints"

let checkpoint_path ~dir ~lsn =
  Filename.concat (checkpoints_dir ~dir) (Printf.sprintf "ckpt-%Ld.rcl" lsn)

let save ~dir ?valid_at ?(retraction_policy = Reconstruct.Reappear_earlier)
    (store : Disk_store.t) : (checkpoint, string) result =
  let st = Disk_store.stats store in
  let effective_valid_at = Option.value valid_at ~default:Int64.max_int in
  let frames = Disk_store.committed_frames store in
  let snap =
    Reconstruct.reconstruct_at_time ~lineage:st.Disk_store.lineage
      ~retraction_policy ~known_at:st.Disk_store.committed_lsn
      ~valid_at:effective_valid_at frames
  in
  let ckpt =
    {
      lineage = st.Disk_store.lineage;
      stream = st.Disk_store.stream;
      cursor_lsn = st.Disk_store.committed_lsn;
      projector_version = snap.Reconstruct.projector_version;
      valid_at;
      retraction_policy;
      canonical_hash = snap.Reconstruct.canonical_hash;
      rows = snap.Reconstruct.rows;
    }
  in
  let path = checkpoint_path ~dir ~lsn:ckpt.cursor_lsn in
  let encoded = encode_checkpoint ckpt in
  let* () = atomic_write_file ~path encoded in
  Ok ckpt

let load_file (path : string) : (checkpoint, string) result =
  let* raw = read_entire_file path in
  decode_checkpoint raw

let is_checkpoint_filename name =
  String.length name > 9
  && String.starts_with ~prefix:"ckpt-" name
  && String.ends_with ~suffix:".rcl" name

let compare_opt_i64 a b =
  match (a, b) with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> Int64.compare x y

let compare_checkpoint (a : checkpoint) (b : checkpoint) : int =
  match Int64.compare a.cursor_lsn b.cursor_lsn with
  | 0 -> (
      match String.compare a.lineage b.lineage with
      | 0 -> (
          match String.compare a.stream b.stream with
          | 0 -> compare_opt_i64 a.valid_at b.valid_at
          | c -> c)
      | c -> c)
  | c -> c

let list ~dir : checkpoint list =
  let cdir = checkpoints_dir ~dir in
  let entries =
    try Array.to_list (Sys.readdir cdir)
    with Sys_error _ | Unix.Unix_error _ -> []
  in
  entries
  |> List.filter is_checkpoint_filename
  |> List.filter_map (fun name ->
         match load_file (Filename.concat cdir name) with
         | Ok ckpt -> Some ckpt
         | Error _ -> None)
  |> List.sort compare_checkpoint

let load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn ~valid_at
    ~retraction_policy : checkpoint option =
  list ~dir
  |> List.filter (fun (c : checkpoint) ->
         c.lineage = lineage
         && c.stream = stream
         && c.projector_version = projector_version
         && c.cursor_lsn <= max_lsn
         && c.valid_at = valid_at
         && c.retraction_policy = retraction_policy)
  |> List.fold_left
       (fun best (c : checkpoint) ->
         match best with
         | None -> Some c
         | Some prev ->
             if c.cursor_lsn >= prev.cursor_lsn then Some c else best)
       None

(* ------------------------------------------------------------------------- *)
(* Incremental checkpoint-accelerated bitemporal reconstruction              *)
(* ------------------------------------------------------------------------- *)

let compare_frame_order (a : Frame.t) (b : Frame.t) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match Int64.compare a.epoch b.epoch with
      | 0 -> Int64.compare a.lsn b.lsn
      | c -> c)
  | c -> c

let dedup_sorted_frames (frames : Frame.t list) : Frame.t list =
  let rec loop acc = function
    | [] -> List.rev acc
    | [ x ] -> List.rev (x :: acc)
    | x :: (y :: _ as rest) ->
        if compare_frame_order x y = 0 then loop acc rest
        else loop (x :: acc) rest
  in
  loop [] frames

let row_of_frame (f : Frame.t) : Reconstruct.rel_row =
  {
    Reconstruct.stream = f.stream;
    entity_type = f.entity_type;
    key = f.key;
    epoch = f.epoch;
    rev = f.rev;
    lsn = f.lsn;
    valid_from_ms = f.valid_from_ms;
    valid_to_ms = f.valid_to_ms;
    kind = f.kind;
    payload = f.payload;
    refs = f.refs;
  }

let compare_row (a : Reconstruct.rel_row) (b : Reconstruct.rel_row) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match String.compare a.entity_type b.entity_type with
      | 0 -> String.compare a.key b.key
      | c -> c)
  | c -> c

let compare_edge (a : Reconstruct.graph_edge) (b : Reconstruct.graph_edge) : int
    =
  match String.compare a.src_stream b.src_stream with
  | 0 -> (
      match String.compare a.src_type b.src_type with
      | 0 -> (
          match String.compare a.src_key b.src_key with
          | 0 -> (
              match String.compare a.edge_kind b.edge_kind with
              | 0 -> (
                  match String.compare a.dst_stream b.dst_stream with
                  | 0 -> (
                      match String.compare a.dst_type b.dst_type with
                      | 0 -> (
                          match String.compare a.dst_key b.dst_key with
                          | 0 -> compare_opt_i64 a.dst_rev b.dst_rev
                          | c -> c)
                      | c -> c)
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

let compare_status (a : Reconstruct.evidence_status)
    (b : Reconstruct.evidence_status) : int =
  match (a, b) with
  | Reconstruct.Changed x, Reconstruct.Changed y -> (
      match Int64.compare x.cited_rev y.cited_rev with
      | 0 -> Int64.compare x.current_rev y.current_rev
      | c -> c)
  | Reconstruct.Changed _, _ -> -1
  | _, Reconstruct.Changed _ -> 1
  | Reconstruct.Retracted x, Reconstruct.Retracted y ->
      Int64.compare x.cited_lsn y.cited_lsn
  | Reconstruct.Retracted _, _ -> -1
  | _, Reconstruct.Retracted _ -> 1
  | Reconstruct.Unavailable, Reconstruct.Unavailable -> 0

let compare_observation (a : Reconstruct.evidence_observation)
    (b : Reconstruct.evidence_observation) : int =
  match String.compare a.decision_stream b.decision_stream with
  | 0 -> (
      match String.compare a.decision_type b.decision_type with
      | 0 -> (
          match String.compare a.decision_key b.decision_key with
          | 0 -> (
              match String.compare a.edge_kind b.edge_kind with
              | 0 -> (
                  match String.compare a.target_stream b.target_stream with
                  | 0 -> (
                      match String.compare a.target_type b.target_type with
                      | 0 -> (
                          match String.compare a.target_key b.target_key with
                          | 0 -> compare_status a.status b.status
                          | c -> c)
                      | c -> c)
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

let kind_to_hash_string = function
  | Frame.Live -> "LIVE"
  | Frame.Tombstone -> "TOMBSTONE"
  | Frame.Retract lsn -> Printf.sprintf "RETRACT(%Ld)" lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      Printf.sprintf "OMITTED(%d,%s,%s)" size digest_hex reason

let policy_to_string = function
  | Reconstruct.Reappear_earlier -> "reappear_earlier"
  | Reconstruct.Suppress -> "suppress"

let status_to_string = function
  | Reconstruct.Changed { cited_rev; current_rev } ->
      Printf.sprintf "changed(%Ld->%Ld)" cited_rev current_rev
  | Reconstruct.Retracted { cited_lsn } ->
      Printf.sprintf "retracted(lsn=%Ld)" cited_lsn
  | Reconstruct.Unavailable -> "unavailable"

let opt_int64_to_string = function
  | None -> "inf"
  | Some v -> Int64.to_string v

let compute_canonical_hash ~lineage ~projector_version ~retraction_policy
    ~known_at ~valid_at ~(rows : Reconstruct.rel_row list)
    ~(observations : Reconstruct.evidence_observation list) : string =
  let header =
    Printf.sprintf "snap|lin=%s|proj=%s|pol=%s|k=%Ld|v=%Ld" lineage
      projector_version (policy_to_string retraction_policy) known_at valid_at
  in
  let row_parts =
    List.map
      (fun (r : Reconstruct.rel_row) ->
        let refs_s =
          r.refs
          |> List.map (fun (e : Frame.ref_edge) ->
                 Printf.sprintf "%s->%s/%s:%s@%s" e.edge_kind e.target_stream
                   e.target_type e.target_key (opt_int64_to_string e.target_rev))
          |> String.concat ";"
        in
        Printf.sprintf "row|%s/%s:%s|e=%Ld|r=%Ld|lsn=%Ld|[%Ld,%s)|%s|%s|%s"
          r.stream r.entity_type r.key r.epoch r.rev r.lsn r.valid_from_ms
          (opt_int64_to_string r.valid_to_ms)
          (kind_to_hash_string r.kind)
          r.payload refs_s)
      rows
  in
  let obs_parts =
    List.map
      (fun (o : Reconstruct.evidence_observation) ->
        Printf.sprintf "obs|%s/%s:%s@%Ld|%s->%s/%s:%s|%s" o.decision_stream
          o.decision_type o.decision_key o.decision_rev o.edge_kind
          o.target_stream o.target_type o.target_key (status_to_string o.status))
      observations
  in
  Crc.blake2b_256_hex (header :: (row_parts @ obs_parts))

let key_retraction_info (store : Disk_store.t) ~retraction_policy ~known_at
    ~valid_at ~stream ~entity_type ~key :
    (int64, int64) Hashtbl.t * (int64, unit) Hashtbl.t * int64 option =
  let frames =
    Disk_store.key_frames store ~entity_type ~key
    |> List.filter (fun (f : Frame.t) -> f.stream = stream && f.lsn <= known_at)
    |> List.sort compare_frame_order
    |> dedup_sorted_frames
  in
  let retracted : (int64, unit) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn ->
          if
            Frame.is_valid_at ~valid_at f && not (Hashtbl.mem retracted f.lsn)
          then Hashtbl.replace retracted target_lsn ()
      | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ())
    (List.rev frames);
  let rev_to_lsn : (int64, int64) Hashtbl.t = Hashtbl.create 8 in
  let retracted_key_lsn = ref None in
  List.iter
    (fun (f : Frame.t) ->
      (match f.kind with
      | Frame.Live | Frame.Omitted _ -> Hashtbl.replace rev_to_lsn f.rev f.lsn
      | Frame.Tombstone | Frame.Retract _ -> ());
      if Frame.is_valid_at ~valid_at f then
        let is_retracted = Hashtbl.mem retracted f.lsn in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier when is_retracted -> ()
            | Reconstruct.Reappear_earlier | Reconstruct.Suppress ->
                retracted_key_lsn := None)
        | Frame.Live | Frame.Omitted _ ->
            if is_retracted then retracted_key_lsn := Some f.lsn
            else retracted_key_lsn := None)
    frames;
  (rev_to_lsn, retracted, !retracted_key_lsn)

let reconstruct_from_checkpoint (ckpt : checkpoint) (delta : Frame.t list)
    ~(store : Disk_store.t) ~retraction_policy ~known_at ~valid_at :
    Reconstruct.snapshot =
  let sorted_delta =
    delta |> List.sort compare_frame_order |> dedup_sorted_frames
  in
  let delta_retracted : (string * int64, unit) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn ->
          if
            Frame.is_valid_at ~valid_at f
            && not (Hashtbl.mem delta_retracted (f.stream, f.lsn))
          then Hashtbl.replace delta_retracted (f.stream, target_lsn) ()
      | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ())
    (List.rev sorted_delta);

  let row_tbl : (string, Reconstruct.rel_row) Hashtbl.t =
    Hashtbl.create (max 16 (List.length ckpt.rows * 2))
  in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      let ck =
        Frame.composite_key ~stream:r.stream ~entity_type:r.entity_type
          ~key:r.key
      in
      Hashtbl.replace row_tbl ck r)
    ckpt.rows;

  List.iter
    (fun (f : Frame.t) ->
      if Frame.is_valid_at ~valid_at f then
        let ck =
          Frame.composite_key ~stream:f.stream ~entity_type:f.entity_type
            ~key:f.key
        in
        let is_retracted = Hashtbl.mem delta_retracted (f.stream, f.lsn) in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier when is_retracted -> ()
            | Reconstruct.Reappear_earlier | Reconstruct.Suppress ->
                Hashtbl.remove row_tbl ck)
        | Frame.Live | Frame.Omitted _ -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier ->
                if not is_retracted then
                  Hashtbl.replace row_tbl ck (row_of_frame f)
            | Reconstruct.Suppress ->
                if is_retracted then Hashtbl.remove row_tbl ck
                else Hashtbl.replace row_tbl ck (row_of_frame f)))
    sorted_delta;

  let rows =
    Hashtbl.fold (fun _ r acc -> r :: acc) row_tbl [] |> List.sort compare_row
  in
  let edges =
    rows
    |> List.concat_map (fun (r : Reconstruct.rel_row) ->
           List.map
             (fun (e : Frame.ref_edge) ->
               {
                 Reconstruct.src_stream = r.stream;
                 src_type = r.entity_type;
                 src_key = r.key;
                 src_rev = r.rev;
                 edge_kind = e.edge_kind;
                 dst_stream = e.target_stream;
                 dst_type = e.target_type;
                 dst_key = e.target_key;
                 dst_rev = e.target_rev;
               })
             r.refs)
    |> List.sort compare_edge
  in

  let key_info_cache :
      ( string * string * string,
        (int64, int64) Hashtbl.t * (int64, unit) Hashtbl.t * int64 option )
      Hashtbl.t =
    Hashtbl.create 16
  in
  let get_key_info ~stream ~entity_type ~key =
    let k = (stream, entity_type, key) in
    match Hashtbl.find_opt key_info_cache k with
    | Some info -> info
    | None ->
        let info =
          key_retraction_info store ~retraction_policy ~known_at ~valid_at
            ~stream ~entity_type ~key
        in
        Hashtbl.replace key_info_cache k info;
        info
  in

  let observe_edge (e : Reconstruct.graph_edge) :
      Reconstruct.evidence_observation option =
    let target_ck =
      Frame.composite_key ~stream:e.dst_stream ~entity_type:e.dst_type
        ~key:e.dst_key
    in
    let mk status =
      Some
        {
          Reconstruct.decision_stream = e.src_stream;
          decision_type = e.src_type;
          decision_key = e.src_key;
          decision_rev = e.src_rev;
          edge_kind = e.edge_kind;
          target_stream = e.dst_stream;
          target_type = e.dst_type;
          target_key = e.dst_key;
          status;
        }
    in
    match e.dst_rev with
    | Some cited_rev -> (
        match Hashtbl.find_opt row_tbl target_ck with
        | Some target_row when target_row.rev = cited_rev -> (
            match target_row.kind with
            | Frame.Omitted _ -> mk Reconstruct.Unavailable
            | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
        | opt_target -> (
            let rev_to_lsn, retracted, _ =
              get_key_info ~stream:e.dst_stream ~entity_type:e.dst_type
                ~key:e.dst_key
            in
            match Hashtbl.find_opt rev_to_lsn cited_rev with
            | Some cited_lsn when Hashtbl.mem retracted cited_lsn ->
                mk (Reconstruct.Retracted { cited_lsn })
            | _ -> (
                match opt_target with
                | None -> mk Reconstruct.Unavailable
                | Some target_row ->
                    mk
                      (Reconstruct.Changed
                         { cited_rev; current_rev = target_row.rev }))))
    | None -> (
        match Hashtbl.find_opt row_tbl target_ck with
        | Some target_row -> (
            match target_row.kind with
            | Frame.Omitted _ -> mk Reconstruct.Unavailable
            | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
        | None -> (
            let _, _, retracted_key_lsn =
              get_key_info ~stream:e.dst_stream ~entity_type:e.dst_type
                ~key:e.dst_key
            in
            match retracted_key_lsn with
            | Some cited_lsn -> mk (Reconstruct.Retracted { cited_lsn })
            | None -> mk Reconstruct.Unavailable))
  in
  let evidence_observations =
    edges |> List.filter_map observe_edge |> List.sort compare_observation
  in
  let canonical_hash =
    compute_canonical_hash ~lineage:ckpt.lineage
      ~projector_version:ckpt.projector_version ~retraction_policy ~known_at
      ~valid_at ~rows ~observations:evidence_observations
  in
  {
    Reconstruct.lineage = ckpt.lineage;
    projector_version = ckpt.projector_version;
    known_at;
    valid_at;
    segments_scanned = 0;
    segments_pruned = 0;
    rows;
    edges;
    evidence_observations;
    canonical_hash;
  }

let compute_coverage ?retention ~known_at (store : Disk_store.t) : coverage =
  let min_retained_lsn =
    match retention with None -> 0L | Some r -> r.min_retained_lsn
  in
  let omitted_lsns =
    match retention with None -> [] | Some r -> r.omitted_lsns
  in
  match retention with
  | Some r when known_at < r.min_retained_lsn ->
      Limited
        {
          reason =
            Printf.sprintf
              "requested known_at (%Ld) precedes min_retained_lsn (%Ld)"
              known_at r.min_retained_lsn;
          min_retained_lsn = r.min_retained_lsn;
        }
  | _ -> (
      match List.find_opt (fun lsn -> lsn <= known_at) omitted_lsns with
      | Some lsn ->
          Limited
            {
              reason =
                Printf.sprintf
                  "lsn %Ld is omitted by retention policy at known_at %Ld" lsn
                  known_at;
              min_retained_lsn;
            }
      | None -> (
          let frames = Disk_store.committed_frames store in
          let omitted_frame =
            List.find_opt
              (fun (f : Frame.t) ->
                f.lsn <= known_at
                &&
                match f.kind with
                | Frame.Omitted _ -> true
                | Frame.Live | Frame.Tombstone | Frame.Retract _ -> false)
              frames
          in
          match omitted_frame with
          | Some f ->
              let detail =
                match f.kind with
                | Frame.Omitted { reason; _ } -> reason
                | Frame.Live | Frame.Tombstone | Frame.Retract _ -> ""
              in
              Limited
                {
                  reason =
                    Printf.sprintf "frame at lsn %Ld is omitted (%s)" f.lsn
                      detail;
                  min_retained_lsn;
                }
          | None -> Complete))

let delta_retracts_pre_checkpoint ~cursor_lsn (delta : Frame.t list) : bool =
  List.exists
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn -> target_lsn <= cursor_lsn
      | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> false)
    delta

let find_matching_checkpoint ~dir ~lineage ~stream ~projector_version ~known_at
    ~valid_at ~retraction_policy : checkpoint option =
  match
    load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn:known_at
      ~valid_at:(Some valid_at) ~retraction_policy
  with
  | Some _ as hit -> hit
  | None when valid_at = Int64.max_int ->
      load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn:known_at
        ~valid_at:None ~retraction_policy
  | None -> None

let reconstruct_with_checkpoint ~dir ?retention
    ?(retraction_policy = Reconstruct.Reappear_earlier) ~known_at ~valid_at
    (store : Disk_store.t) : Reconstruct.snapshot * coverage * bool =
  let st = Disk_store.stats store in
  let lineage = st.Disk_store.lineage in
  let stream = st.Disk_store.stream in
  let projector_version = Reconstruct.default_projector_version in
  let coverage = compute_coverage ?retention ~known_at store in
  let full_fold () =
    let frames = Disk_store.committed_frames store in
    let snap =
      Reconstruct.reconstruct_at_time ~lineage ~projector_version
        ~retraction_policy ~known_at ~valid_at frames
    in
    (snap, coverage, false)
  in
  match
    find_matching_checkpoint ~dir ~lineage ~stream ~projector_version ~known_at
      ~valid_at ~retraction_policy
  with
  | None -> full_fold ()
  | Some ckpt ->
      let delta =
        Disk_store.replay store ~after_lsn:ckpt.cursor_lsn ~limit:max_int
        |> List.filter (fun (f : Frame.t) -> f.lsn <= known_at)
      in
      if delta_retracts_pre_checkpoint ~cursor_lsn:ckpt.cursor_lsn delta then
        full_fold ()
      else
        let snap =
          reconstruct_from_checkpoint ckpt delta ~store ~retraction_policy
            ~known_at ~valid_at
        in
        (snap, coverage, true)

(* ------------------------------------------------------------------------- *)
(* DuckDB/Arrow-friendly NDJSON export                                       *)
(* ------------------------------------------------------------------------- *)

let json_escape_into buf s =
  Buffer.add_char buf '"';
  for i = 0 to String.length s - 1 do
    match s.[i] with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | c when Char.code c < 0x20 ->
        Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  done;
  Buffer.add_char buf '"'

let add_json_opt_i64 buf = function
  | None -> Buffer.add_string buf "null"
  | Some v -> Buffer.add_string buf (Int64.to_string v)

let add_ref_edge_json buf (e : Frame.ref_edge) =
  Buffer.add_string buf "{\"edge_kind\":";
  json_escape_into buf e.edge_kind;
  Buffer.add_string buf ",\"target_stream\":";
  json_escape_into buf e.target_stream;
  Buffer.add_string buf ",\"target_type\":";
  json_escape_into buf e.target_type;
  Buffer.add_string buf ",\"target_key\":";
  json_escape_into buf e.target_key;
  Buffer.add_string buf ",\"target_rev\":";
  add_json_opt_i64 buf e.target_rev;
  Buffer.add_char buf '}'

let kind_label = function
  | Frame.Live -> "live"
  | Frame.Tombstone -> "tombstone"
  | Frame.Retract _ -> "retract"
  | Frame.Omitted _ -> "omitted"

let export_ndjson (snap : Reconstruct.snapshot) : string =
  let buf = Buffer.create (max 256 (List.length snap.rows * 192)) in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      Buffer.add_string buf "{\"lineage\":";
      json_escape_into buf snap.lineage;
      Buffer.add_string buf ",\"projector_version\":";
      json_escape_into buf snap.projector_version;
      Buffer.add_string buf ",\"known_at\":";
      Buffer.add_string buf (Int64.to_string snap.known_at);
      Buffer.add_string buf ",\"valid_at\":";
      Buffer.add_string buf (Int64.to_string snap.valid_at);
      Buffer.add_string buf ",\"stream\":";
      json_escape_into buf r.stream;
      Buffer.add_string buf ",\"entity_type\":";
      json_escape_into buf r.entity_type;
      Buffer.add_string buf ",\"key\":";
      json_escape_into buf r.key;
      Buffer.add_string buf ",\"epoch\":";
      Buffer.add_string buf (Int64.to_string r.epoch);
      Buffer.add_string buf ",\"rev\":";
      Buffer.add_string buf (Int64.to_string r.rev);
      Buffer.add_string buf ",\"lsn\":";
      Buffer.add_string buf (Int64.to_string r.lsn);
      Buffer.add_string buf ",\"valid_from_ms\":";
      Buffer.add_string buf (Int64.to_string r.valid_from_ms);
      Buffer.add_string buf ",\"valid_to_ms\":";
      add_json_opt_i64 buf r.valid_to_ms;
      Buffer.add_string buf ",\"kind\":";
      json_escape_into buf (kind_label r.kind);
      Buffer.add_string buf ",\"payload\":";
      json_escape_into buf r.payload;
      Buffer.add_string buf ",\"refs_count\":";
      Buffer.add_string buf (string_of_int (List.length r.refs));
      Buffer.add_string buf ",\"refs\":[";
      List.iteri
        (fun idx e ->
          if idx > 0 then Buffer.add_char buf ',';
          add_ref_edge_json buf e)
        r.refs;
      Buffer.add_string buf "],\"canonical_hash\":";
      json_escape_into buf snap.canonical_hash;
      Buffer.add_string buf "}\n")
    snap.rows;
  Buffer.contents buf
