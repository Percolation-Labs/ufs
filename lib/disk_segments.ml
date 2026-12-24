open Disk_io

type open_summary = {
  recovered_records : int;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
}

type t = {
  dir : string;
  limit : int;
  max_hot : int option;
  mutable meta : Disk_meta.t;
  mutable groups : Frame.t Dynarray.t option array;
  mutable seg_tails : (int64 * int32) array;
  mutable indexes : Disk_segment_index.t list;
  mutable total_records : int;
  mutable dependencies : bool;
}

let depends (f : Frame.t) = f.refs <> [] || match f.kind with Frame.Retract _ -> true | _ -> false
let name id = Printf.sprintf "seg-%08d.rcl" id
let path t id = Filename.concat t.dir (name id)
let sizes m = match m.Disk_meta.segments with [] -> [ Option.get m.committed_bytes ] | xs -> xs
let bytes t = Option.get t.meta.committed_bytes
let active_path t = path t (List.length (sizes t.meta))
let checked = function Ok x -> x | Error e -> failwith e

let descriptor file flags f =
  let fd = Unix.openfile file flags 0o644 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

let ensure_index dir (expected : Disk_segment_index.t) =
  match Disk_segment_index.read ~dir ~id:expected.id with
  | Ok actual when actual = expected -> actual
  | _ -> Disk_segment_index.write ~dir expected; expected

let index_of_summary ~id (s : Disk_recovery.stream_summary) : Disk_segment_index.t =
  { id; bytes = s.end_offset; first_lsn = s.first_lsn; last_lsn = s.last_lsn;
    min_valid = s.min_valid; max_valid = s.max_valid; has_retractions = s.has_retractions; digest = s.digest }

let initialize_segment dir existing =
  if not existing then
    descriptor (Filename.concat dir (name 1)) [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] (fun fd ->
        write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8; fsync_fd fd)

let open_files ~dir ~max_segment_bytes ?max_hot_segments ?(on_frame = ignore) ~existing m =
  if max_segment_bytes < 8 then invalid_arg "max_segment_bytes must be at least 8";
  initialize_segment dir existing;
  let ext_opts = match m.Disk_meta.segments with [] -> [ m.committed_bytes ] | xs -> List.map Option.some xs in
  let n_segs = List.length ext_opts in
  let hot_from = match max_hot_segments with None -> 0 | Some k -> max 0 (n_segs - max 1 k) in
  let groups = Array.make n_segs None and seg_tails = Array.make n_segs (0L, 0l) in
  let extents = Array.make n_segs 8 and idxs_rev = ref [] in
  let last_lsn = ref 0L and last_crc = ref 0l and total_rec = ref 0 and trunc = ref 0 and deps = ref false in
  List.iteri (fun i extent ->
      let keep_hot = i >= hot_from in
      let da = if keep_hot then Some (Dynarray.create ()) else None in
      let seg_path = Filename.concat dir (name (i + 1)) in
      let s =
        descriptor seg_path [ Unix.O_RDONLY ] (fun fd ->
            checked (Disk_recovery.scan_stream ~fd ~start_lsn:!last_lsn ~start_crc:!last_crc
                       ~on_frame:(fun f ->
                         (match da with Some d -> Dynarray.add_last d f | None -> ());
                         on_frame f)
                       { m with committed_bytes = extent }))
      in
      if s.truncated_bytes > 0 then
        descriptor seg_path [ Unix.O_RDWR ] (fun fd -> ftruncate_fd fd s.end_offset; fsync_fd fd);
      extents.(i) <- s.end_offset;
      groups.(i) <- da;
      seg_tails.(i) <- (s.last_lsn, s.last_crc);
      last_lsn := s.last_lsn; last_crc := s.last_crc;
      total_rec := !total_rec + s.record_count; trunc := !trunc + s.truncated_bytes;
      if s.has_dependencies then deps := true;
      if i < n_segs - 1 then idxs_rev := ensure_index dir (index_of_summary ~id:(i + 1) s) :: !idxs_rev)
    ext_opts;
  if (m.committed_bytes <> None && !last_lsn <> m.committed_lsn) || !last_lsn < m.committed_lsn then
    failwith "committed frontier mismatch";
  let ext_list = Array.to_list extents in
  let total_bytes = List.fold_left ( + ) 0 ext_list in
  let meta = { m with committed_bytes = Some total_bytes; committed_lsn = !last_lsn; segments = ext_list } in
  checked (Disk_meta.write_meta_atomic ~dir ~meta_path:(Filename.concat dir "meta.rcl") meta);
  let t =
    { dir; limit = max_segment_bytes; max_hot = max_hot_segments; meta; groups; seg_tails;
      indexes = List.rev !idxs_rev; total_records = !total_rec; dependencies = !deps }
  in
  (t, { recovered_records = !total_rec; end_offset = total_bytes; last_lsn = !last_lsn;
        last_crc = !last_crc; truncated_bytes = !trunc })

let sealed t = t.indexes

type seg_run = {
  seg_id : int; file_offset : int; buf_pos : int;
  mutable byte_len : int; mutable end_offset : int; mutable rev_frames : Frame.t list;
}

let split_runs t buffer frames =
  let extents = sizes t.meta in
  let id = ref (List.length extents) and offset = ref (List.hd (List.rev extents)) in
  let pos = ref 0 and runs = ref [] in
  List.iter (fun f ->
      let length = Int32.to_int (Bytes.get_int32_be buffer !pos) + 8 in
      if !offset > 8 && length > t.limit - !offset then (incr id; offset := 8);
      (match !runs with
      | cur :: _ when cur.seg_id = !id && cur.buf_pos + cur.byte_len = !pos && cur.end_offset = !offset ->
          cur.byte_len <- cur.byte_len + length; cur.end_offset <- cur.end_offset + length; cur.rev_frames <- f :: cur.rev_frames
      | _ -> runs := { seg_id = !id; file_offset = !offset; buf_pos = !pos; byte_len = length; end_offset = !offset + length; rev_frames = [ f ] } :: !runs);
      offset := !offset + length; pos := !pos + length) frames;
  List.rev !runs

let write_runs t buffer runs =
  let existing_count = List.length (sizes t.meta) in
  List.iter (fun run ->
      let is_new = run.seg_id > existing_count in
      let flags = if is_new then [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] else [ Unix.O_RDWR ] in
      descriptor (path t run.seg_id) flags (fun fd ->
          if is_new then write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8;
          ignore (Unix.lseek fd run.file_offset Unix.SEEK_SET);
          write_all fd buffer run.buf_pos run.byte_len; fsync_fd fd)) runs;
  fsync_dir t.dir

let publish t meta =
  checked (Disk_meta.write_meta_atomic ~dir:t.dir ~meta_path:(Filename.concat t.dir "meta.rcl") meta)

let read_disk_segment t seg_idx =
  let start_lsn, start_crc = if seg_idx = 0 then (0L, 0l) else t.seg_tails.(seg_idx - 1) in
  let extent = List.nth (sizes t.meta) seg_idx in
  let r =
    descriptor (path t (seg_idx + 1)) [ Unix.O_RDONLY ] (fun fd ->
        checked (Disk_recovery.scan ~fd ~start_lsn ~start_crc { t.meta with committed_bytes = Some extent }))
  in
  r.frames

let append ?raft_cursor t buffer frames =
  let runs = split_runs t buffer frames in
  write_runs t buffer runs;
  let old_n = Array.length t.groups in
  let max_id = List.fold_left (fun n r -> max n r.seg_id) old_n runs in
  let groups = if max_id = old_n then t.groups else Array.init max_id (fun i -> if i < old_n then t.groups.(i) else Some (Dynarray.create ())) in
  let seg_tails = if max_id = old_n then t.seg_tails else Array.init max_id (fun i -> if i < old_n then t.seg_tails.(i) else (0L, 0l)) in
  let old_ext = Array.of_list (sizes t.meta) in
  let extents = Array.init max_id (fun i -> if i < Array.length old_ext then old_ext.(i) else 8) in
  List.iter (fun run ->
      let idx = run.seg_id - 1 in
      let ordered = List.rev run.rev_frames in
      (match groups.(idx) with Some da -> List.iter (Dynarray.add_last da) ordered | None -> ());
      let last_f = List.hd run.rev_frames in
      seg_tails.(idx) <- (last_f.Frame.lsn, last_f.chain_crc);
      extents.(idx) <- run.end_offset) runs;
  let ext_list = Array.to_list extents in
  let cached_len = List.length t.indexes and n_sealed = max 0 (max_id - 1) in
  let new_indexes =
    List.init n_sealed (fun i ->
        if i < cached_len then List.nth t.indexes i
        else
          let fs = match groups.(i) with Some da -> Dynarray.to_list da | None -> read_disk_segment t i in
          ensure_index t.dir (Disk_segment_index.build ~id:(i + 1) ~bytes:extents.(i) fs))
  in
  (match t.max_hot with
  | None -> ()
  | Some k ->
      let hot_from = max 0 (max_id - max 1 k) in
      for i = 0 to hot_from - 1 do groups.(i) <- None done);
  let last = List.hd (List.rev frames) in
  let applied_raft_index, applied_raft_term = Option.value raft_cursor ~default:(t.meta.applied_raft_index, t.meta.applied_raft_term) in
  let meta = { t.meta with segments = ext_list; committed_bytes = Some (List.fold_left ( + ) 0 ext_list);
               committed_lsn = last.Frame.lsn; applied_raft_index; applied_raft_term } in
  publish t meta;
  t.meta <- meta; t.groups <- groups; t.seg_tails <- seg_tails; t.indexes <- new_indexes;
  t.total_records <- t.total_records + List.length frames;
  t.dependencies <- t.dependencies || List.exists depends frames

let advance_raft_cursor t ~index ~term =
  let meta = { t.meta with applied_raft_index = index; applied_raft_term = term } in
  publish t meta; t.meta <- meta

let raft_cursor t = (t.meta.applied_raft_index, t.meta.applied_raft_term)
let extents t = sizes t.meta
let total_records t = t.total_records
let hot_segments t = Array.fold_left (fun acc g -> if Option.is_some g then acc + 1 else acc) 0 t.groups

let verify t =
  try
    let ext_opts = List.map Option.some (sizes t.meta) in
    let last = ref 0L and crc = ref 0l and count = ref 0 and mats = ref [] in
    List.iteri (fun i extent ->
        descriptor (path t (i + 1)) [ Unix.O_RDONLY ] (fun fd ->
            let s = checked (Disk_recovery.scan_stream ~fd ~start_lsn:!last ~start_crc:!crc
                               ~on_frame:(fun f -> mats := Frame.digest_material f :: !mats)
                               { t.meta with committed_bytes = extent }) in
            last := s.last_lsn; crc := s.last_crc; count := !count + s.record_count)) ext_opts;
    Ok (!count, !last, Crc.blake2b_256_hex (List.rev !mats))
  with Failure e -> Error e | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let frames t ~segment =
  try
    if segment < 1 || segment >= Array.length t.groups then Error "unknown or active segment"
    else
      let fs = read_disk_segment t (segment - 1) in
      let extent = List.nth (sizes t.meta) (segment - 1) in
      let expected = Disk_segment_index.build ~id:segment ~bytes:extent fs in
      let pinned = List.nth t.indexes (segment - 1) in
      match Disk_segment_index.read ~dir:t.dir ~id:segment with
      | Ok index when index = expected && index = pinned -> Ok fs
      | _ -> Error "sealed index mismatch"
  with Failure e -> Error e | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let seg_frames_opt t i = match t.groups.(i) with Some da -> Dynarray.to_list da | None -> read_disk_segment t i

let bsearch_da (da : Frame.t Dynarray.t) target =
  let rec loop lo hi =
    if lo >= hi then None
    else let mid = lo + ((hi - lo) lsr 1) in let f = Dynarray.get da mid in
         let c = Int64.compare f.Frame.lsn target in
         if c = 0 then Some f else if c < 0 then loop (mid + 1) hi else loop lo mid
  in
  loop 0 (Dynarray.length da)

let stream_disk_segment t i ~on_frame =
  let extent = List.nth (sizes t.meta) i in
  let start_lsn, start_crc = if i = 0 then (0L, 0l) else t.seg_tails.(i - 1) in
  descriptor (path t (i + 1)) [ Unix.O_RDONLY ] (fun fd ->
      try
        ignore (checked (Disk_recovery.scan_stream ~fd ~start_lsn ~start_crc ~on_frame
                           { t.meta with committed_bytes = Some extent }))
      with Exit -> ())

let find_lsn t target =
  let n = Array.length t.groups in
  let rec find_seg i =
    if i >= n then None
    else
      let seg_last, _ = t.seg_tails.(i) in
      if Int64.compare target seg_last <= 0 then
        match t.groups.(i) with
        | Some da -> bsearch_da da target
        | None ->
            let found = ref None in
            stream_disk_segment t i ~on_frame:(fun (f : Frame.t) ->
                let c = Int64.compare f.lsn target in
                if c = 0 then (found := Some f; raise Exit)
                else if c > 0 then raise Exit);
            !found
      else find_seg (i + 1)
  in
  find_seg 0

let replay t ~after_lsn ~limit =
  if limit <= 0 then []
  else
    let n = Array.length t.groups and acc = ref [] and rem = ref limit in
    for i = 0 to n - 1 do
      if !rem > 0 && Int64.compare (fst t.seg_tails.(i)) after_lsn > 0 then
        match t.groups.(i) with
        | Some da ->
            let len = Dynarray.length da in
            let rec bs lo hi =
              if lo >= hi then lo
              else let mid = lo + ((hi - lo) lsr 1) in
                   if Int64.compare (Dynarray.get da mid).Frame.lsn after_lsn <= 0 then bs (mid + 1) hi else bs lo mid
            in
            let start = bs 0 len in
            let stop = min len (start + !rem) in
            for j = start to stop - 1 do acc := Dynarray.get da j :: !acc; decr rem done
        | None ->
            stream_disk_segment t i ~on_frame:(fun (f : Frame.t) ->
                if Int64.compare f.lsn after_lsn > 0 then (
                  acc := f :: !acc; decr rem;
                  if !rem <= 0 then raise Exit))
    done;
    List.rev !acc

let all_frames t =
  let n = Array.length t.groups in
  let rec loop i acc = if i < 0 then acc else loop (i - 1) (seg_frames_opt t i @ acc) in
  loop (n - 1) []

let candidates t ~valid_at =
  let n = Array.length t.groups in
  let rec loop i acc =
    if i < 0 then acc
    else
      let inc = t.dependencies || i = n - 1 || Disk_segment_index.may_contain ~valid_at (List.nth t.indexes i) in
      loop (i - 1) (if inc then seg_frames_opt t i @ acc else acc)
  in
  loop (n - 1) []

let header_bytes t lengths =
  let offset = ref (List.hd (List.rev (sizes t.meta))) and overhead = ref 0 in
  List.iter (fun n -> if !offset > 8 && n > t.limit - !offset then (offset := 8; overhead := !overhead + 8); offset := !offset + n) lengths;
  !overhead

let max_segment_bytes t = t.limit
