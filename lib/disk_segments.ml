open Disk_io

type open_summary = {
  recovered_records : int; end_offset : int; last_lsn : int64; last_crc : int32; truncated_bytes : int;
}

type t = {
  dir : string; limit : int; max_hot : int option; ro_pool : Disk_io.Fd_pool.t;
  mutable meta : Disk_meta.t; mutable extents_arr : int array;
  mutable groups : Frame.t Dynarray.t option array; mutable seg_tails : (int64 * int32) array;
  mutable hints : Disk_segment_hint.fence_only option array; mutable seg_offsets : (int * int) Dynarray.t option array;
  mutable indexes : Disk_segment_index.t list; mutable total_records : int; mutable dependencies : bool;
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

let initialize_segment dir existing =
  if not existing then
    descriptor (Filename.concat dir (name 1)) [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] (fun fd ->
        write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8; fsync_fd fd)

let open_files ~dir ~max_segment_bytes ?max_hot_segments ?max_retry_entries
    ?(on_frame = ignore) ?(on_bounded_validity = ignore) ?on_keydir_snap ~existing m =
  if max_segment_bytes < 8 then invalid_arg "max_segment_bytes must be at least 8";
  initialize_segment dir existing;
  let o =
    Disk_segments_open.open_segments ~dir ?max_hot_segments ?max_retry_entries
      ~on_frame ~on_bounded_validity ?on_keydir_snap m
  in
  let meta = { m with committed_bytes = Some o.total_bytes; committed_lsn = o.last_lsn; segments = o.extents } in
  checked (Disk_meta.write_meta_atomic ~dir ~meta_path:(Filename.concat dir "meta.rcl") meta);
  let n_segs = Array.length o.groups in
  let seg_offsets = Array.make n_segs None in
  let t =
    { dir; limit = max_segment_bytes; max_hot = max_hot_segments; ro_pool = Disk_io.Fd_pool.create ~max_open:8;
      meta; extents_arr = Array.of_list o.extents; groups = o.groups;
      seg_tails = o.seg_tails; hints = o.hints; seg_offsets; indexes = o.indexes;
      total_records = o.total_records; dependencies = o.dependencies }
  in
  (t, { recovered_records = o.total_records; end_offset = o.total_bytes; last_lsn = o.last_lsn;
        last_crc = o.last_crc; truncated_bytes = o.truncated_bytes })

let sealed t = t.indexes

type seg_run = {
  seg_id : int; file_offset : int; buf_pos : int;
  mutable byte_len : int; mutable end_offset : int;
  mutable rev_entries : (int * int * Frame.t) list;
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
          cur.byte_len <- cur.byte_len + length; cur.end_offset <- cur.end_offset + length;
          cur.rev_entries <- (!offset, length, f) :: cur.rev_entries
      | _ -> runs := { seg_id = !id; file_offset = !offset; buf_pos = !pos; byte_len = length;
                       end_offset = !offset + length; rev_entries = [ (!offset, length, f) ] } :: !runs);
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

let build_and_write_hint t ~seg_idx ~extent ~seg_tails groups seg_offsets =
  let id = seg_idx + 1 in
  let start_lsn, start_crc = if seg_idx = 0 then (0L, 0l) else seg_tails.(seg_idx - 1) in
  let entries =
    match (groups.(seg_idx), seg_offsets.(seg_idx)) with
    | Some da, Some oa when Dynarray.length da = Dynarray.length oa ->
        List.init (Dynarray.length da) (fun k -> let off, len = Dynarray.get oa k in (off, len, Dynarray.get da k))
    | _ ->
        let acc = ref [] in
        descriptor (path t id) [ Unix.O_RDONLY ] (fun fd ->
            ignore (checked (Disk_recovery.scan_stream_offsets ~fd ~start_lsn ~start_crc
                               ~on_frame:(fun ~offset ~len f -> acc := (offset, len, f) :: !acc)
                               { t.meta with committed_bytes = Some extent })));
        List.rev !acc
  in
  let h = Disk_segment_hint.build_from_offsets ~id ~bytes:extent ~start_lsn ~start_crc entries in
  Disk_segment_hint.write ~dir:t.dir h;
  Disk_segment_hint.strip_for_ram h

let append ?raft_cursor t buffer frames =
  let runs = split_runs t buffer frames in
  write_runs t buffer runs;
  let old_n = Array.length t.groups in
  let max_id = List.fold_left (fun n r -> max n r.seg_id) old_n runs in
  let grow def arr = if max_id = old_n then arr else Array.init max_id (fun i -> if i < old_n then arr.(i) else def ()) in
  let groups = grow (fun () -> Some (Dynarray.create ())) t.groups in
  let seg_tails = grow (fun () -> (0L, 0l)) t.seg_tails in
  let hints = grow (fun () -> None) t.hints in
  let seg_offsets = grow (fun () -> Some (Dynarray.create ())) t.seg_offsets in
  let old_ext = Array.of_list (sizes t.meta) in
  let extents = Array.init max_id (fun i -> if i < Array.length old_ext then old_ext.(i) else 8) in
  List.iter (fun run ->
      let idx = run.seg_id - 1 in
      let ordered = List.rev run.rev_entries in
      (match groups.(idx) with Some da -> List.iter (fun (_, _, f) -> Dynarray.add_last da f) ordered | None -> ());
      (match seg_offsets.(idx) with Some oa -> List.iter (fun (o, l, _) -> Dynarray.add_last oa (o, l)) ordered | None -> ());
      let _, _, last_f = List.hd run.rev_entries in
      seg_tails.(idx) <- (last_f.Frame.lsn, last_f.chain_crc);
      extents.(idx) <- run.end_offset) runs;
  let ext_list = Array.to_list extents in
  let cached_len = List.length t.indexes and n_sealed = max 0 (max_id - 1) in
  let new_indexes =
    List.init n_sealed (fun i ->
        if i < cached_len then List.nth t.indexes i
        else (
          let fs = match groups.(i) with Some da -> Dynarray.to_list da | None -> read_disk_segment t i in
          let idx = ensure_index t.dir (Disk_segment_index.build ~id:(i + 1) ~bytes:extents.(i) fs) in
          hints.(i) <- Some (build_and_write_hint t ~seg_idx:i ~extent:extents.(i) ~seg_tails groups seg_offsets);
          seg_offsets.(i) <- None;
          idx))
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
  t.meta <- meta; t.extents_arr <- extents; t.groups <- groups; t.seg_tails <- seg_tails; t.hints <- hints;
  t.seg_offsets <- seg_offsets; t.indexes <- new_indexes;
  t.total_records <- t.total_records + List.length frames;
  t.dependencies <- t.dependencies || List.exists depends frames

let advance_raft_cursor t ~index ~term =
  let meta = { t.meta with applied_raft_index = index; applied_raft_term = term } in
  publish t meta; t.meta <- meta

let raft_cursor t = (t.meta.applied_raft_index, t.meta.applied_raft_term)
let extents t = sizes t.meta
let total_records t = t.total_records
let hot_segments t = Array.fold_left (fun acc g -> if Option.is_some g then acc + 1 else acc) 0 t.groups
let seg_tails t = t.seg_tails
let has_dependencies t = t.dependencies
let dir t = t.dir
let verify t = Disk_segments_open.verify_parallel ~dir:t.dir t.meta (sizes t.meta)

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

let stream_disk_segment ?start_offset t i ~on_frame =
  let extent = t.extents_arr.(i) and id = i + 1 in
  let off = Option.value ~default:8 start_offset in
  Disk_io.Fd_pool.with_fd t.ro_pool ~id ~path:(path t id) (fun fd ->
      Disk_recovery.scan_from_offset ~fd ~offset:off ~boundary:extent ~on_frame)

let find_lsn t target =
  let n = Array.length t.groups in
  let rec find_seg i =
    if i >= n then None
    else if Int64.compare target (fst t.seg_tails.(i)) <= 0 then
      match t.groups.(i) with
      | Some da -> bsearch_da da target
      | None ->
          let start_offset = Option.map (fun h -> Disk_segment_hint.fencepost_offset h ~target_lsn:target) t.hints.(i) in
          let found = ref None in
          stream_disk_segment ?start_offset t i ~on_frame:(fun (f : Frame.t) ->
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
            for j = start to min len (start + !rem) - 1 do acc := Dynarray.get da j :: !acc; decr rem done
        | None ->
            let start_offset =
              Option.map (fun h -> Disk_segment_hint.fencepost_offset h ~target_lsn:(Int64.succ after_lsn)) t.hints.(i)
            in
            stream_disk_segment ?start_offset t i ~on_frame:(fun (f : Frame.t) ->
                if Int64.compare f.lsn after_lsn > 0 then (acc := f :: !acc; decr rem; if !rem <= 0 then raise Exit))
    done;
    List.rev !acc

let all_frames t =
  let rec loop i acc = if i < 0 then acc else loop (i - 1) (seg_frames_opt t i @ acc) in
  loop (Array.length t.groups - 1) []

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

let active_fence t =
  let i = Array.length t.groups - 1 in
  if i < 0 then [||]
  else match (t.groups.(i), t.seg_offsets.(i)) with
  | Some da, Some oa when Dynarray.length da = Dynarray.length oa && Dynarray.length da > 0 ->
      let n = Dynarray.length da and stride = Disk_segment_hint.stride in
      Array.init ((n + stride - 1) / stride) (fun k ->
          let idx = k * stride in
          { Disk_segment_hint.lsn = (Dynarray.get da idx).Frame.lsn; offset = fst (Dynarray.get oa idx) })
  | _ -> (match t.hints.(i) with Some h -> h.f_fenceposts | None -> [||])

let close t = Disk_io.Fd_pool.close t.ro_pool
