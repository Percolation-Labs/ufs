(* Parallel multi-domain segment recovery, hint-accelerated tiered reopen, and
   parallel seam-verified verify_disk over sealed RCL1 segments. *)

open Disk_io

type opened = {
  groups : Frame.t Dynarray.t option array; seg_tails : (int64 * int32) array;
  hints : Disk_segment_hint.fence_only option array; indexes : Disk_segment_index.t list;
  extents : int list; total_records : int; total_bytes : int;
  last_lsn : int64; last_crc : int32; truncated_bytes : int; dependencies : bool;
}

let seg_name id = Printf.sprintf "seg-%08d.rcl" id
let checked = function Ok x -> x | Error e -> failwith e
let descriptor file flags f = let fd = Unix.openfile file flags 0o644 in Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)
let ensure_index dir (expected : Disk_segment_index.t) =
  match Disk_segment_index.read ~dir ~id:expected.id with Ok actual when actual = expected -> actual | _ -> Disk_segment_index.write ~dir expected; expected
let index_of_summary ~id (s : Disk_recovery.stream_summary) : Disk_segment_index.t =
  { id; bytes = s.end_offset; first_lsn = s.first_lsn; last_lsn = s.last_lsn;
    min_valid = s.min_valid; max_valid = s.max_valid; has_retractions = s.has_retractions; digest = s.digest }

let map_parallel = Disk_keydir_snap.map_parallel

let try_hint_open ~dir ~max_hot ~retry_cap ~on_frame ~on_bounded_validity (m : Disk_meta.t) ext_arr =
  let n_segs = Array.length ext_arr in
  let hot_from = max 0 (n_segs - max 1 max_hot) in
  if hot_from <= 0 || m.committed_bytes = None then None
  else
    try
      let cold_meta = map_parallel (Array.sub ext_arr 0 hot_from) (fun i ext_opt ->
          let id = i + 1 and ext = Option.get ext_opt in
          let p = Filename.concat dir (seg_name id) in
          if not (Sys.file_exists p) || (Unix.stat p).Unix.st_size < ext then None
          else match (Disk_segment_hint.read ~dir ~id, Disk_segment_index.read ~dir ~id) with
          | Ok h, Ok idx when h.id = id && h.bytes = ext && idx.id = id && idx.bytes = ext && idx.last_lsn = h.last_lsn -> Some (h, idx) | _ -> None) in
      let prev_lsn = ref 0L and prev_crc = ref 0l and cold_recs = ref 0 and deps = ref false and any_bv = ref false in
      let hints_arr = Array.make n_segs None and seg_tails = Array.make n_segs (0L, 0l) in
      let idxs_rev = ref [] and cold_hs = Array.make hot_from None in
      for i = 0 to hot_from - 1 do
        match cold_meta.(i) with None -> raise Exit
        | Some (h, idx) ->
            if h.start_lsn <> !prev_lsn || h.start_crc <> !prev_crc then raise Exit;
            prev_lsn := h.last_lsn; prev_crc := h.last_crc; cold_recs := !cold_recs + h.record_count;
            if h.has_dependencies then deps := true; if h.has_bounded_validity then any_bv := true;
            seg_tails.(i) <- (h.last_lsn, h.last_crc); hints_arr.(i) <- Some (Disk_segment_hint.strip_for_ram h);
            idxs_rev := idx :: !idxs_rev; cold_hs.(i) <- Some h
      done;
      let groups = Array.make n_segs None and extents = Array.init n_segs (fun i -> Option.get ext_arr.(i)) in
      let hot_recs = ref 0 and trunc = ref 0 and hot_keys = Hashtbl.create 1024 in
      let last_lsn = ref !prev_lsn and last_crc = ref !prev_crc in
      for i = hot_from to n_segs - 1 do
        let da = Dynarray.create () and off_rev = ref [] and seg_p = Filename.concat dir (seg_name (i + 1)) in
        let seg_start_lsn = !last_lsn and seg_start_crc = !last_crc in
        let s = descriptor seg_p [ Unix.O_RDONLY ] (fun fd ->
            checked (Disk_recovery.scan_stream_offsets ~compute_digest:(i < n_segs - 1) ~fd ~start_lsn:seg_start_lsn ~start_crc:seg_start_crc
                       ~on_frame:(fun ~offset ~len f ->
                         Dynarray.add_last da f; Hashtbl.replace hot_keys (f.entity_type, f.key) ();
                         if i < n_segs - 1 then off_rev := (offset, len, f) :: !off_rev)
                       { m with committed_bytes = ext_arr.(i) })) in
        if s.truncated_bytes > 0 then descriptor seg_p [ Unix.O_RDWR ] (fun fd -> ftruncate_fd fd s.end_offset; fsync_fd fd);
        extents.(i) <- s.end_offset; groups.(i) <- Some da; seg_tails.(i) <- (s.last_lsn, s.last_crc);
        last_lsn := s.last_lsn; last_crc := s.last_crc; hot_recs := !hot_recs + s.record_count; trunc := !trunc + s.truncated_bytes;
        if s.has_dependencies then deps := true; if s.has_bounded_validity then any_bv := true;
        if i < n_segs - 1 then (
          idxs_rev := ensure_index dir (index_of_summary ~id:(i + 1) s) :: !idxs_rev;
          let h = Disk_segment_hint.build_from_offsets ~id:(i + 1) ~bytes:s.end_offset ~start_lsn:seg_start_lsn ~start_crc:seg_start_crc (List.rev !off_rev) in
          Disk_segment_hint.write ~dir h; hints_arr.(i) <- Some (Disk_segment_hint.strip_for_ram h))
      done;
      if !hot_recs < retry_cap || !last_lsn <> m.committed_lsn then raise Exit;
      (* Step 3: Merge cold winning keys not shadowed by hot tail, and pread them in parallel *)
      let best_cold : (string * string, int * Disk_segment_hint.key_loc) Hashtbl.t = Hashtbl.create 1024 in
      let by_seg : (int, (int * int) list) Hashtbl.t = Hashtbl.create 32 in
      let push_loc i loc = Hashtbl.replace by_seg i (loc :: Option.value (Hashtbl.find_opt by_seg i) ~default:[]) in
      for i = 0 to hot_from - 1 do
        let h = Option.get cold_hs.(i) in
        Array.iter (fun (w : Disk_segment_hint.key_loc) ->
            let k = (w.entity_type, w.key) in
            if not (Hashtbl.mem hot_keys k) then
              match Hashtbl.find_opt best_cold k with
              | Some (_, prev) when prev.lsn >= w.lsn -> ()
              | _ -> Hashtbl.replace best_cold k (i, w)) h.winners;
        Array.iter (fun (r : Disk_segment_hint.frame_loc) -> push_loc i (r.offset, r.len)) h.retracts
      done;
      Hashtbl.iter (fun _ (i, (w : Disk_segment_hint.key_loc)) -> push_loc i (w.offset, w.len)) best_cold;
      let seg_jobs = Array.of_list (Hashtbl.fold (fun i locs acc -> (i, locs) :: acc) by_seg []) in
      let fetched_chunks =
        map_parallel seg_jobs (fun _ (i, locs) ->
            let sorted = List.sort (fun (a, _) (b, _) -> Int.compare a b) locs in
            descriptor (Filename.concat dir (seg_name (i + 1))) [ Unix.O_RDONLY ] (fun fd ->
                List.map (fun (offset, len) -> checked (Disk_segment_hint.pread_frame_at ~fd ~offset ~len)) sorted))
      in
      let cold_frames = Array.fold_left (fun acc xs -> List.rev_append xs acc) [] fetched_chunks
                        |> List.sort (fun (a : Frame.t) b -> Int64.compare a.lsn b.lsn) in
      (* Step 4: Replay cold winners first, then hot tail frames in ascending LSN order *)
      if !any_bv then on_bounded_validity ();
      List.iter on_frame cold_frames;
      for i = hot_from to n_segs - 1 do
        Option.iter (Dynarray.iter on_frame) groups.(i)
      done;
      let ext_list = Array.to_list extents in
      Some { groups; seg_tails; hints = hints_arr; indexes = List.rev !idxs_rev; extents = ext_list;
             total_records = !cold_recs + !hot_recs; total_bytes = List.fold_left ( + ) 0 ext_list;
             last_lsn = !last_lsn; last_crc = !last_crc; truncated_bytes = !trunc; dependencies = !deps }
    with _ -> None

let parallel_full_open ~dir ?max_hot_segments ~on_frame ~on_bounded_validity (m : Disk_meta.t) ext_arr =
  let n_segs = Array.length ext_arr in
  let hot_from = match max_hot_segments with None -> 0 | Some k -> max 0 (n_segs - max 1 k) in
  let use_par = n_segs >= 4 && m.committed_bytes <> None in
  let scan_one i ext_opt =
    let keep_hot = i >= hot_from and is_sealed = i < n_segs - 1 in
    let da = Dynarray.create () and off_rev = ref [] in
    let seg_p = Filename.concat dir (seg_name (i + 1)) in
    let s =
      descriptor seg_p [ Unix.O_RDONLY ] (fun fd ->
          checked (Disk_recovery.scan_stream_offsets ~allow_any_start:use_par ~compute_digest:is_sealed ~fd ~start_lsn:0L ~start_crc:0l
                     ~on_frame:(fun ~offset ~len f ->
                       if keep_hot || use_par then Dynarray.add_last da f;
                       if is_sealed then off_rev := (offset, len, f) :: !off_rev;
                       if not use_par then on_frame f)
                     { m with committed_bytes = ext_opt }))
    in
    if s.truncated_bytes > 0 then
      descriptor seg_p [ Unix.O_RDWR ] (fun fd -> ftruncate_fd fd s.end_offset; fsync_fd fd);
    let idx_opt = if is_sealed then Some (ensure_index dir (index_of_summary ~id:(i + 1) s)) else None in
    let hint_opt =
      if is_sealed then (
        let h = Disk_segment_hint.build_from_offsets ~id:(i + 1) ~bytes:s.end_offset
            ~start_lsn:(if s.record_count = 0 then 0L else Int64.pred s.first_lsn)
            ~start_crc:s.first_prev_crc (List.rev !off_rev) in
        Disk_segment_hint.write ~dir h;
        Some (Disk_segment_hint.strip_for_ram h))
      else None
    in
    ((if keep_hot then Some da else None), (if use_par && not keep_hot then Some da else None), s, idx_opt, hint_opt)
  in
  let groups = Array.make n_segs None and seg_tails = Array.make n_segs (0L, 0l) in
  let hints = Array.make n_segs None and extents = Array.make n_segs 8 and idxs_rev = ref [] in
  let last_lsn = ref 0L and last_crc = ref 0l and total_rec = ref 0 and trunc = ref 0 and deps = ref false in
  let process_item i (da_hot, da_cold, (s : Disk_recovery.stream_summary), idx_opt, hint_opt) =
    if use_par && s.record_count > 0 then (
      if s.first_lsn <> Int64.succ !last_lsn || s.first_prev_crc <> !last_crc then
        failwith "Recovery refused; original committed bytes preserved: cross-segment seam mismatch";
      Option.iter (Dynarray.iter on_frame) da_cold;
      Option.iter (Dynarray.iter on_frame) da_hot);
    if s.has_bounded_validity then on_bounded_validity ();
    extents.(i) <- s.end_offset; groups.(i) <- da_hot; hints.(i) <- hint_opt;
    if s.record_count > 0 then (last_lsn := s.last_lsn; last_crc := s.last_crc);
    seg_tails.(i) <- (!last_lsn, !last_crc);
    total_rec := !total_rec + s.record_count; trunc := !trunc + s.truncated_bytes;
    if s.has_dependencies then deps := true;
    Option.iter (fun idx -> idxs_rev := idx :: !idxs_rev) idx_opt
  in
  if use_par then (
    let wave = 8 and start = ref 0 in
    while !start < n_segs do
      let count = min wave (n_segs - !start) in
      let sub = Array.sub ext_arr !start count in
      let chunk = map_parallel sub (fun j ext_opt -> scan_one (!start + j) ext_opt) in
      for j = 0 to count - 1 do process_item (!start + j) chunk.(j) done;
      start := !start + count
    done)
  else (
    let st_lsn = ref 0L and st_crc = ref 0l in
    for i = 0 to n_segs - 1 do
      let keep_hot = i >= hot_from and is_sealed = i < n_segs - 1 in
      let da = if keep_hot then Some (Dynarray.create ()) else None and off_rev = ref [] in
      let seg_p = Filename.concat dir (seg_name (i + 1)) in
      let s_lsn = !st_lsn and s_crc = !st_crc in
      let s =
        descriptor seg_p [ Unix.O_RDONLY ] (fun fd ->
            checked (Disk_recovery.scan_stream_offsets ~compute_digest:is_sealed ~fd ~start_lsn:s_lsn ~start_crc:s_crc
                       ~on_frame:(fun ~offset ~len f ->
                         (match da with Some d -> Dynarray.add_last d f | None -> ());
                         if is_sealed then off_rev := (offset, len, f) :: !off_rev;
                         on_frame f)
                       { m with committed_bytes = ext_arr.(i) }))
      in
      if s.truncated_bytes > 0 then
        descriptor seg_p [ Unix.O_RDWR ] (fun fd -> ftruncate_fd fd s.end_offset; fsync_fd fd);
      st_lsn := s.last_lsn; st_crc := s.last_crc;
      let idx_opt = if is_sealed then Some (ensure_index dir (index_of_summary ~id:(i + 1) s)) else None in
      let hint_opt =
        if is_sealed then (
          let h = Disk_segment_hint.build_from_offsets ~id:(i + 1) ~bytes:s.end_offset
              ~start_lsn:s_lsn ~start_crc:s_crc (List.rev !off_rev) in
          Disk_segment_hint.write ~dir h;
          Some (Disk_segment_hint.strip_for_ram h))
        else None
      in
      process_item i (da, None, s, idx_opt, hint_opt)
    done);
  if (m.committed_bytes <> None && !last_lsn <> m.committed_lsn) || !last_lsn < m.committed_lsn then
    failwith "committed frontier mismatch";
  let ext_list = Array.to_list extents in
  { groups; seg_tails; hints; indexes = List.rev !idxs_rev; extents = ext_list;
    total_records = !total_rec; total_bytes = List.fold_left ( + ) 0 ext_list;
    last_lsn = !last_lsn; last_crc = !last_crc; truncated_bytes = !trunc; dependencies = !deps }

let try_keydir_snap_open ~dir ~on_frame ~on_bounded_validity ~on_keydir_snap (m : Disk_meta.t) ext_arr =
  if m.committed_bytes = None then None
  else
    let ext_list = Array.to_list (Array.map Option.get ext_arr) and n_segs = Array.length ext_arr in
    match Disk_keydir_snap.read ~dir with
    | Error _ -> None
    | Ok snap ->
        if snap.lineage <> m.lineage || snap.stream <> m.stream
           || snap.snap_lsn > m.committed_lsn || List.length snap.extents > n_segs
        then None
        else
          try
            for i = 0 to n_segs - 1 do
              let p = Filename.concat dir (seg_name (i + 1)) in
              if not (Sys.file_exists p) || (Unix.stat p).Unix.st_size < Option.get ext_arr.(i) then raise Exit
            done;
            let n_sealed = max 0 (n_segs - 1) in
            let sealed_meta =
              map_parallel (Array.sub ext_arr 0 n_sealed) (fun i ext_opt ->
                  let id = i + 1 and ext = Option.get ext_opt in
                  match (Disk_segment_hint.read_prefix ~dir ~id, Disk_segment_index.read ~dir ~id) with
                  | Ok pfx, Ok idx when pfx.p_id = id && pfx.p_bytes = ext && idx.id = id && idx.bytes = ext && idx.last_lsn = pfx.p_last_lsn -> Some (pfx, idx)
                  | _ -> None)
            in
            let prev_lsn = ref 0L and prev_crc = ref 0l and hints = Array.make n_segs None and idxs_rev = ref [] in
            let seg_tails = Array.make n_segs (0L, 0l) and total_recs = ref 0 in
            let deps = ref snap.has_dependencies and any_bv = ref snap.has_bounded_validity in
            for i = 0 to n_sealed - 1 do
              match sealed_meta.(i) with
              | None -> raise Exit
              | Some (pfx, idx) ->
                  if pfx.p_start_lsn <> !prev_lsn || pfx.p_start_crc <> !prev_crc then raise Exit;
                  prev_lsn := pfx.p_last_lsn; prev_crc := pfx.p_last_crc; seg_tails.(i) <- (pfx.p_last_lsn, pfx.p_last_crc);
                  total_recs := !total_recs + pfx.p_record_count;
                  if pfx.p_has_dependencies then deps := true; if pfx.p_has_bounded_validity then any_bv := true;
                  hints.(i) <- Some pfx.p_fence; idxs_rev := idx :: !idxs_rev
            done;
            if snap.snap_lsn = m.committed_lsn && snap.extents = ext_list && Array.length snap.seg_tails = n_segs then (
              seg_tails.(n_segs - 1) <- snap.seg_tails.(n_segs - 1);
              if Array.length snap.active_fenceposts > 0 then
                hints.(n_segs - 1) <- Some { Disk_segment_hint.f_id = n_segs; f_bytes = Option.get ext_arr.(n_segs - 1); f_fenceposts = snap.active_fenceposts };
              if !any_bv then on_bounded_validity (); on_keydir_snap snap;
              Some { groups = Array.make n_segs None; seg_tails; hints; indexes = List.rev !idxs_rev; extents = ext_list;
                     total_records = snap.total_records; total_bytes = List.fold_left ( + ) 0 ext_list;
                     last_lsn = snap.snap_lsn; last_crc = snap.snap_crc; truncated_bytes = 0; dependencies = !deps })
            else if Int64.sub m.committed_lsn snap.snap_lsn > 500_000L then None
            else (
              let groups = Array.make n_segs None and tail_frames = ref [] in
              for i = 0 to n_sealed - 1 do
                if Int64.compare (fst seg_tails.(i)) snap.snap_lsn > 0 then
                  let off = Disk_segment_hint.fencepost_offset (Option.get hints.(i)) ~target_lsn:(Int64.succ snap.snap_lsn) in
                  descriptor (Filename.concat dir (seg_name (i + 1))) [ Unix.O_RDONLY ] (fun fd ->
                      Disk_recovery.scan_from_offset ~fd ~offset:off ~boundary:(Option.get ext_arr.(i))
                        ~on_frame:(fun f -> if Int64.compare f.lsn snap.snap_lsn > 0 then tail_frames := f :: !tail_frames))
              done;
              let act_idx = n_segs - 1 and da = Dynarray.create () and act_p = Filename.concat dir (seg_name n_segs) in
              let s = descriptor act_p [ Unix.O_RDONLY ] (fun fd ->
                  checked (Disk_recovery.scan_stream_offsets ~compute_digest:false ~fd ~start_lsn:!prev_lsn ~start_crc:!prev_crc
                             ~on_frame:(fun ~offset:_ ~len:_ f -> Dynarray.add_last da f; if Int64.compare f.lsn snap.snap_lsn > 0 then tail_frames := f :: !tail_frames)
                             { m with committed_bytes = ext_arr.(act_idx) })) in
              if s.truncated_bytes > 0 then descriptor act_p [ Unix.O_RDWR ] (fun fd -> ftruncate_fd fd s.end_offset; fsync_fd fd);
              if s.last_lsn <> m.committed_lsn then raise Exit;
              groups.(act_idx) <- Some da; seg_tails.(act_idx) <- (s.last_lsn, s.last_crc);
              total_recs := !total_recs + s.record_count;
              if s.has_dependencies then deps := true; if s.has_bounded_validity then any_bv := true;
              if !any_bv then on_bounded_validity (); on_keydir_snap snap;
              List.iter on_frame (List.rev !tail_frames);
              Some { groups; seg_tails; hints; indexes = List.rev !idxs_rev; extents = ext_list;
                     total_records = !total_recs; total_bytes = List.fold_left ( + ) 0 ext_list;
                     last_lsn = s.last_lsn; last_crc = s.last_crc; truncated_bytes = s.truncated_bytes; dependencies = !deps })
          with _ -> None

let open_segments ~dir ?max_hot_segments ?max_retry_entries ~on_frame ~on_bounded_validity ?on_keydir_snap (m : Disk_meta.t) =
  let ext_arr = Array.of_list (match m.Disk_meta.segments with [] -> [ m.committed_bytes ] | xs -> List.map Option.some xs) in
  match (match (max_hot_segments, on_keydir_snap) with Some _, Some cb -> try_keydir_snap_open ~dir ~on_frame ~on_bounded_validity ~on_keydir_snap:cb m ext_arr | _ -> None) with
  | Some res -> res
  | None -> (match (max_hot_segments, max_retry_entries) with
      | Some k, Some retry_cap -> (match try_hint_open ~dir ~max_hot:k ~retry_cap ~on_frame ~on_bounded_validity m ext_arr with Some res -> res | None -> parallel_full_open ~dir ?max_hot_segments ~on_frame ~on_bounded_validity m ext_arr)
      | _ -> parallel_full_open ~dir ?max_hot_segments ~on_frame ~on_bounded_validity m ext_arr)

let verify_parallel ~dir (m : Disk_meta.t) extents =
  try
    let results = map_parallel (Array.of_list extents) (fun i extent ->
        descriptor (Filename.concat dir (seg_name (i + 1))) [ Unix.O_RDONLY ] (fun fd ->
            checked (Disk_recovery.verify_segment_fast ~fd { m with committed_bytes = Some extent }))) in
    let last = ref 0L and crc = ref 0l and count = ref 0 and non_empty = ref [] and total_len = ref 0 in
    Array.iter (fun (v : Disk_recovery.verify_segment_result) ->
        if v.v_count > 0 then (
          if v.v_first_lsn <> Int64.succ !last || v.v_first_prev_crc <> !crc then failwith "cross-segment chain mismatch";
          last := v.v_last_lsn; crc := v.v_last_crc; count := !count + v.v_count;
          if !non_empty <> [] then incr total_len;
          total_len := !total_len + Buffer.length v.v_digests_buf;
          non_empty := v.v_digests_buf :: !non_empty)) results;
    let combined = Bytes.create !total_len and pos = ref 0 in
    List.iteri (fun idx b ->
        if idx > 0 then (Bytes.unsafe_set combined !pos '\x1f'; incr pos);
        let n = Buffer.length b in
        Buffer.blit b 0 combined !pos n; pos := !pos + n) (List.rev !non_empty);
    Ok (!count, !last, Digest.BLAKE256.to_hex (Digest.BLAKE256.bytes combined))
  with Failure e -> Error e | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
