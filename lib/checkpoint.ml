(* Durable CRC32C-checked bitemporal checkpoints, retention-aware coverage
   reporting, and NDJSON relational export (UFS-VIEW-1). *)

type coverage = Checkpoint_fold.coverage =
  | Complete
  | Limited of { reason : string; min_retained_lsn : int64 }

type retention_policy = Checkpoint_fold.retention_policy = {
  min_retained_lsn : int64;
  omitted_lsns : int64 list;
}

type checkpoint = Checkpoint_codec.checkpoint = {
  lineage : string;
  stream : string;
  cursor_lsn : int64;
  projector_version : string;
  valid_at : int64 option;
  retraction_policy : Reconstruct.retraction_policy;
  canonical_hash : string;
  rows : Reconstruct.rel_row list;
}

let ( let* ) = Result.bind
let tmp_seq = ref 0

let atomic_write_file ~(path : string) (data : string) : (unit, string) result =
  let dir = Filename.dirname path in
  let* () = Disk_io.mkdir_p dir in
  incr tmp_seq;
  let tmp_path = Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !tmp_seq in
  try
    let fd = Unix.openfile tmp_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    let closed = ref false in
    let cleanup () =
      if not !closed then (
        closed := true;
        try Unix.close fd with Unix.Unix_error _ -> ());
      try Unix.unlink tmp_path with Unix.Unix_error _ -> ()
    in
    try
      Disk_io.write_all fd (Bytes.unsafe_of_string data) 0 (String.length data);
      Disk_io.fsync_fd fd;
      closed := true;
      Unix.close fd;
      Unix.rename tmp_path path;
      Disk_io.fsync_dir dir;
      Ok ()
    with exn ->
      cleanup ();
      raise exn
  with Unix.Unix_error (err, fn, _) ->
    Error (Printf.sprintf "atomic_write_file(%s): %s: %s" path fn (Unix.error_message err))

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
    Error (Printf.sprintf "read_entire_file(%s): %s: %s" path fn (Unix.error_message err))

let checkpoints_dir ~dir = Filename.concat dir "checkpoints"
let checkpoint_path ~dir ~lsn = Filename.concat (checkpoints_dir ~dir) (Printf.sprintf "ckpt-%Ld.rcl" lsn)

let save ~dir ?valid_at ?(retraction_policy = Reconstruct.Reappear_earlier) (store : Disk_store.t) :
    (checkpoint, string) result =
  let st = Disk_store.stats store in
  let effective_valid_at = Option.value valid_at ~default:Int64.max_int in
  let frames =
    match valid_at with
    | None -> (match Disk_store.head_frames_if_fast store with Some fs -> fs | None -> Disk_store.committed_frames store)
    | Some _ -> Disk_store.committed_frames store
  in
  let snap =
    Reconstruct.reconstruct_at_time ~scope:(st.Disk_store.lineage, st.Disk_store.stream)
      ~retraction_policy ~known_at:st.Disk_store.committed_lsn ~valid_at:effective_valid_at frames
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
  let* () = atomic_write_file ~path:(checkpoint_path ~dir ~lsn:ckpt.cursor_lsn) (Checkpoint_codec.encode ckpt) in
  Disk_store.save_keydir_snap store;
  Ok ckpt

let load_file (path : string) : (checkpoint, string) result =
  let* raw = read_entire_file path in
  Checkpoint_codec.decode raw

let is_checkpoint_filename name =
  String.length name > 9 && String.starts_with ~prefix:"ckpt-" name && String.ends_with ~suffix:".rcl" name

let checkpoint_lsn_of_filename name =
  if not (is_checkpoint_filename name) then None
  else Int64.of_string_opt (String.sub name 5 (String.length name - 9))

let compare_opt_i64 a b =
  match (a, b) with None, None -> 0 | None, Some _ -> -1 | Some _, None -> 1 | Some x, Some y -> Int64.compare x y

let compare_checkpoint (a : checkpoint) (b : checkpoint) : int =
  match Int64.compare a.cursor_lsn b.cursor_lsn with
  | 0 -> (
      match String.compare a.lineage b.lineage with
      | 0 -> (match String.compare a.stream b.stream with 0 -> compare_opt_i64 a.valid_at b.valid_at | c -> c)
      | c -> c)
  | c -> c

let list ~dir : checkpoint list =
  let cdir = checkpoints_dir ~dir in
  let entries =
    try Array.to_list (Sys.readdir cdir) with Sys_error _ | Unix.Unix_error _ -> []
  in
  entries
  |> List.filter is_checkpoint_filename
  |> List.filter_map (fun name -> Result.to_option (load_file (Filename.concat cdir name)))
  |> List.sort compare_checkpoint

let try_unlink path =
  try
    Unix.unlink path;
    true
  with Unix.Unix_error (Unix.ENOENT, _, _) -> false

let prune ~dir ~keep : int =
  let keep = max 1 keep in
  let cdir = checkpoints_dir ~dir in
  let entries =
    try Array.to_list (Sys.readdir cdir) with Sys_error _ | Unix.Unix_error _ -> []
  in
  let candidates =
    entries
    |> List.filter_map (fun name ->
           match checkpoint_lsn_of_filename name with
           | Some lsn -> Some (lsn, name)
           | None -> None)
    |> List.sort (fun (l1, _) (l2, _) -> Int64.compare l2 l1)
  in
  let kept = ref 0 and removed = ref 0 in
  List.iter
    (fun (_lsn, name) ->
      let path = Filename.concat cdir name in
      if !kept < keep then (
        match load_file path with
        | Ok _ -> incr kept
        | Error _ -> ())
      else if try_unlink path then incr removed)
    candidates;
  if !removed > 0 then (try Disk_io.fsync_dir cdir with _ -> ());
  !removed

let load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn ~valid_at ~retraction_policy :
    checkpoint option =
  let cdir = checkpoints_dir ~dir in
  let entries =
    try Array.to_list (Sys.readdir cdir) with Sys_error _ | Unix.Unix_error _ -> []
  in
  entries
  |> List.filter_map (fun name ->
         match checkpoint_lsn_of_filename name with
         | Some lsn when lsn <= max_lsn -> Some (lsn, name)
         | _ -> None)
  |> List.sort (fun (l1, _) (l2, _) -> Int64.compare l2 l1)
  |> List.find_map (fun (_lsn, name) ->
         match load_file (Filename.concat cdir name) with
         | Ok c
           when c.lineage = lineage && c.stream = stream
                && c.projector_version = projector_version && c.cursor_lsn <= max_lsn
                && c.valid_at = valid_at && c.retraction_policy = retraction_policy ->
             Some c
         | _ -> None)

let find_matching_checkpoint ~dir ~lineage ~stream ~projector_version ~known_at ~valid_at ~retraction_policy =
  match
    load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn:known_at ~valid_at:(Some valid_at)
      ~retraction_policy
  with
  | Some _ as hit -> hit
  | None when valid_at = Int64.max_int ->
      load_latest ~dir ~lineage ~stream ~projector_version ~max_lsn:known_at ~valid_at:None
        ~retraction_policy
  | None -> None

let reconstruct_with_checkpoint ~dir ?retention ?(retraction_policy = Reconstruct.Reappear_earlier)
    ~known_at ~valid_at (store : Disk_store.t) : Reconstruct.snapshot * coverage * bool =
  let st = Disk_store.stats store in
  let lineage = st.Disk_store.lineage and stream = st.Disk_store.stream in
  let coverage = Checkpoint_fold.compute_coverage ?retention ~known_at store in
  let full_fold () =
    let snap =
      Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~retraction_policy ~known_at ~valid_at
        (Disk_store.committed_frames store)
    in
    (snap, coverage, false)
  in
  match
    find_matching_checkpoint ~dir ~lineage ~stream ~projector_version:Reconstruct.projector_version
      ~known_at ~valid_at ~retraction_policy
  with
  | None -> full_fold ()
  | Some ckpt ->
      let delta =
        Disk_store.replay store ~after_lsn:ckpt.cursor_lsn ~limit:max_int
        |> List.filter (fun (f : Frame.t) -> f.lsn <= known_at)
      in
      if Checkpoint_fold.delta_retracts_pre_checkpoint ~cursor_lsn:ckpt.cursor_lsn delta then
        full_fold ()
      else
        ( Checkpoint_fold.reconstruct_from_checkpoint ckpt delta ~store ~retraction_policy ~known_at
            ~valid_at,
          coverage,
          true )

let export_ndjson = Checkpoint_fold.export_ndjson
