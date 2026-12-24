open Disk_io

type t = {
  dir : string;
  limit : int;
  mutable meta : Disk_meta.t;
  mutable groups : Frame.t Dynarray.t array;
  mutable indexes : Disk_segment_index.t list;
  mutable dependencies : bool;
}

let depends (f : Frame.t) =
  f.refs <> [] || match f.kind with Frame.Retract _ -> true | _ -> false

let name id = Printf.sprintf "seg-%08d.rcl" id
let path t id = Filename.concat t.dir (name id)

let sizes m =
  match m.Disk_meta.segments with
  | [] -> [ Option.get m.committed_bytes ]
  | xs -> xs

let bytes t = Option.get t.meta.committed_bytes
let active_path t = path t (List.length (sizes t.meta))
let checked = function Ok x -> x | Error e -> failwith e

let descriptor file flags f =
  let fd = Unix.openfile file flags 0o644 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

let scan_files = Disk_recovery.scan_files

let indexes ?(cached = []) dir extents (groups : Frame.t Dynarray.t array) =
  let n_sealed = max 0 (Array.length groups - 1) in
  let cached_len = List.length cached in
  List.init n_sealed (fun i ->
      if i < cached_len then List.nth cached i
      else
        let frames = Dynarray.to_list groups.(i) in
        let expected = Disk_segment_index.build ~id:(i + 1) ~bytes:(List.nth extents i) frames in
        match Disk_segment_index.read ~dir ~id:expected.id with
        | Ok actual when actual = expected -> actual
        | _ ->
            Disk_segment_index.write ~dir expected;
            expected)

let truncate_tails dir results =
  List.iteri
    (fun i (r : Disk_recovery.recovered) ->
      if r.truncated_bytes > 0 then
        descriptor
          (Filename.concat dir (name (i + 1)))
          [ Unix.O_RDWR ]
          (fun fd ->
            ftruncate_fd fd r.end_offset;
            fsync_fd fd))
    results

let recovery_report t results (last : Disk_recovery.recovered) frame_lists =
  {
    last with
    frames = List.concat frame_lists;
    end_offset = bytes t;
    truncated_bytes =
      List.fold_left
        (fun n (r : Disk_recovery.recovered) -> n + r.truncated_bytes)
        0 results;
  }

let initialize_segment dir existing =
  if not existing then
    descriptor
      (Filename.concat dir (name 1))
      [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ]
      (fun fd ->
        write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8;
        fsync_fd fd)

let open_files ~dir ~max_segment_bytes ~existing m =
  if max_segment_bytes < 8 then
    invalid_arg "max_segment_bytes must be at least 8";
  initialize_segment dir existing;
  let results = scan_files dir m in
  let extents =
    List.map (fun (r : Disk_recovery.recovered) -> r.end_offset) results
  in
  let frame_lists =
    List.map (fun (r : Disk_recovery.recovered) -> r.frames) results
  in
  let groups = Array.of_list (List.map Dynarray.of_list frame_lists) in
  truncate_tails dir results;
  let last = List.hd (List.rev results) in
  let meta =
    {
      m with
      committed_bytes = Some (List.fold_left ( + ) 0 extents);
      committed_lsn = last.last_lsn;
      segments = extents;
    }
  in
  checked
    (Disk_meta.write_meta_atomic ~dir
       ~meta_path:(Filename.concat dir "meta.rcl")
       meta);
  let t =
    {
      dir;
      limit = max_segment_bytes;
      meta;
      groups;
      indexes = indexes dir extents groups;
      dependencies = List.exists (List.exists depends) frame_lists;
    }
  in
  let recovered = recovery_report t results last frame_lists in
  (t, recovered)

let sealed t = t.indexes

(* Coalesce contiguous buffer ranges per target segment: 1 write syscall per touched segment, zero Bytes.sub copies. *)
type seg_run = {
  seg_id : int;
  file_offset : int;
  buf_pos : int;
  mutable byte_len : int;
  mutable end_offset : int;
  mutable rev_frames : Frame.t list;
}

let split_runs t buffer frames =
  let extents = sizes t.meta in
  let id = ref (List.length extents)
  and offset = ref (List.hd (List.rev extents)) in
  let pos = ref 0 and runs = ref [] in
  List.iter
    (fun f ->
      let length = Int32.to_int (Bytes.get_int32_be buffer !pos) + 8 in
      if !offset > 8 && length > t.limit - !offset then (
        incr id;
        offset := 8);
      (match !runs with
      | cur :: _ when cur.seg_id = !id && cur.buf_pos + cur.byte_len = !pos && cur.end_offset = !offset ->
          cur.byte_len <- cur.byte_len + length;
          cur.end_offset <- cur.end_offset + length;
          cur.rev_frames <- f :: cur.rev_frames
      | _ ->
          runs :=
            { seg_id = !id; file_offset = !offset; buf_pos = !pos; byte_len = length;
              end_offset = !offset + length; rev_frames = [ f ] }
            :: !runs);
      offset := !offset + length;
      pos := !pos + length)
    frames;
  List.rev !runs

let write_runs t buffer runs =
  let existing_count = List.length (sizes t.meta) in
  List.iter
    (fun run ->
      let is_new = run.seg_id > existing_count in
      let flags = if is_new then [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] else [ Unix.O_RDWR ] in
      descriptor (path t run.seg_id) flags (fun fd ->
          if is_new then write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8;
          ignore (Unix.lseek fd run.file_offset Unix.SEEK_SET);
          write_all fd buffer run.buf_pos run.byte_len;
          fsync_fd fd))
    runs;
  fsync_dir t.dir

let publish t meta =
  checked
    (Disk_meta.write_meta_atomic ~dir:t.dir
       ~meta_path:(Filename.concat t.dir "meta.rcl")
       meta)

let apply_runs t runs =
  let max_id = List.fold_left (fun n r -> max n r.seg_id) (Array.length t.groups) runs in
  let groups =
    if max_id = Array.length t.groups then t.groups
    else
      Array.init max_id (fun i ->
          if i < Array.length t.groups then t.groups.(i) else Dynarray.create ())
  in
  let old_extents = sizes t.meta in
  let old_ext_arr = Array.of_list old_extents in
  let extents =
    Array.init max_id (fun i -> if i < Array.length old_ext_arr then old_ext_arr.(i) else 8)
  in
  List.iter
    (fun run ->
      let da = groups.(run.seg_id - 1) in
      List.iter (Dynarray.add_last da) (List.rev run.rev_frames);
      extents.(run.seg_id - 1) <- run.end_offset)
    runs;
  (groups, Array.to_list extents)

let append ?raft_cursor t buffer frames =
  let runs = split_runs t buffer frames in
  write_runs t buffer runs;
  let groups, extents = apply_runs t runs in
  let index = indexes ~cached:t.indexes t.dir extents groups in
  let last = List.hd (List.rev frames) in
  let applied_raft_index, applied_raft_term =
    Option.value raft_cursor ~default:(t.meta.applied_raft_index, t.meta.applied_raft_term)
  in
  let meta =
    {
      t.meta with
      segments = extents;
      committed_bytes = Some (List.fold_left ( + ) 0 extents);
      committed_lsn = last.Frame.lsn;
      applied_raft_index;
      applied_raft_term;
    }
  in
  publish t meta;
  t.meta <- meta;
  t.groups <- groups;
  t.indexes <- index;
  t.dependencies <- t.dependencies || List.exists depends frames

let advance_raft_cursor t ~index ~term =
  let meta = { t.meta with applied_raft_index = index; applied_raft_term = term } in
  publish t meta;
  t.meta <- meta

let raft_cursor t = (t.meta.applied_raft_index, t.meta.applied_raft_term)
let extents t = sizes t.meta

let verify t =
  try
    Ok
      (List.concat_map
         (fun (r : Disk_recovery.recovered) -> r.frames)
         (scan_files t.dir t.meta))
  with
  | Failure e -> Error e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let frames t ~segment =
  try
    if segment < 1 || segment >= Array.length t.groups then
      Error "unknown or active segment"
    else
      let start_lsn, start_crc =
        if segment = 1 then (0L, 0l)
        else
          let prev_da = t.groups.(segment - 2) in
          let f = Dynarray.get prev_da (Dynarray.length prev_da - 1) in
          (f.Frame.lsn, f.chain_crc)
      in
      let extent = List.nth (sizes t.meta) (segment - 1) in
      let r =
        descriptor (path t segment) [ Unix.O_RDONLY ] (fun fd ->
            checked
              (Disk_recovery.scan ~fd ~start_lsn ~start_crc
                 { t.meta with committed_bytes = Some extent }))
      in
      let expected =
        Disk_segment_index.build ~id:segment ~bytes:r.end_offset r.frames
      in
      let pinned = List.nth t.indexes (segment - 1) in
      match Disk_segment_index.read ~dir:t.dir ~id:segment with
      | Ok index when index = expected && index = pinned -> Ok r.frames
      | _ -> Error "sealed index mismatch"
  with
  | Failure e -> Error e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let candidates t ~valid_at =
  let n = Array.length t.groups in
  let collect_group i acc =
    let da = t.groups.(i) in
    let rec loop j acc = if j < 0 then acc else loop (j - 1) (Dynarray.get da j :: acc) in
    loop (Dynarray.length da - 1) acc
  in
  let rec loop i acc =
    if i < 0 then acc
    else
      let include_seg =
        t.dependencies || i = n - 1
        || Disk_segment_index.may_contain ~valid_at (List.nth t.indexes i)
      in
      loop (i - 1) (if include_seg then collect_group i acc else acc)
  in
  loop (n - 1) []

let header_bytes t lengths =
  let offset = ref (List.hd (List.rev (sizes t.meta))) and overhead = ref 0 in
  List.iter
    (fun n ->
      if !offset > 8 && n > t.limit - !offset then (
        offset := 8;
        overhead := !overhead + 8);
      offset := !offset + n)
    lengths;
  !overhead

let max_segment_bytes t = t.limit
