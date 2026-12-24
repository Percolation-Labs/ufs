(* Explicit bitemporal retention boundary (min_retained_lsn) and safe
   sealed-segment GC planning with CRC32C-checked persistence. *)

type policy = {
  max_segments : int option;
  max_bytes : int option;
  min_keep_lsn : int64;
}

type state = {
  min_retained_lsn : int64;
  pruned_segments : int list;
  verified_backup_lsn : int64;
  checkpoint_lsn : int64;
  updated_at_ms : int64;
}

type coverage_error = {
  min_retained_lsn : int64;
  requested_known_at : int64;
  reason : string;
}

type plan = {
  eligible_segments : Disk_segment_index.t list;
  new_min_retained_lsn : int64;
  bytes_reclaimable : int;
  safe_watermark_lsn : int64;
}

let ( let* ) = Result.bind
let magic = "RCRT1"
let tmp_seq = ref 0

let empty_state =
  {
    min_retained_lsn = 0L;
    pruned_segments = [];
    verified_backup_lsn = 0L;
    checkpoint_lsn = 0L;
    updated_at_ms = 0L;
  }

let retention_path ~dir = Filename.concat dir "retention.rcl"

let encode_body (st : state) =
  let segs = String.concat "," (List.map string_of_int st.pruned_segments) in
  Printf.sprintf "%s\n%Ld\n%s\n%Ld\n%Ld\n%Ld\n" magic st.min_retained_lsn segs
    st.verified_backup_lsn st.checkpoint_lsn st.updated_at_ms

let encode_state (st : state) =
  let body = encode_body st in
  body ^ Printf.sprintf "%08lx\n" (Crc.crc32c body)

let parse_int_list = function
  | "" -> Ok []
  | s ->
      let parts = String.split_on_char ',' s in
      let rec go acc = function
        | [] -> Ok (List.rev acc)
        | p :: tl -> (
            match int_of_string_opt p with
            | Some n when n > 0 -> go (n :: acc) tl
            | _ -> Error ("invalid pruned segment id: " ^ p))
      in
      go [] parts

let decode_state raw =
  match String.split_on_char '\n' raw with
  | [ m; min_s; segs_s; bkp_s; ckpt_s; upd_s; crc_s; "" ] when m = magic -> (
      match
        ( Int64.of_string_opt min_s,
          parse_int_list segs_s,
          Int64.of_string_opt bkp_s,
          Int64.of_string_opt ckpt_s,
          Int64.of_string_opt upd_s )
      with
      | Some min_retained_lsn, Ok pruned_segments, Some verified_backup_lsn, Some checkpoint_lsn, Some updated_at_ms
        when min_retained_lsn >= 0L && verified_backup_lsn >= 0L && checkpoint_lsn >= 0L && updated_at_ms >= 0L ->
          let st = { min_retained_lsn; pruned_segments; verified_backup_lsn; checkpoint_lsn; updated_at_ms } in
          let expected_crc = Printf.sprintf "%08lx" (Crc.crc32c (encode_body st)) in
          if String.equal expected_crc crc_s then Ok st
          else Error "retention.rcl checksum mismatch"
      | _, Error e, _, _, _ -> Error ("retention.rcl: " ^ e)
      | _ -> Error "retention.rcl contains invalid numeric fields")
  | _ -> Error "retention.rcl malformed encoding"

let save_state ~dir (st : state) =
  let* () = Disk_io.mkdir_p dir in
  let path = retention_path ~dir in
  incr tmp_seq;
  let tmp = Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !tmp_seq in
  let payload = encode_state st in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    let closed = ref false in
    Fun.protect
      ~finally:(fun () ->
        if not !closed then (try Unix.close fd with Unix.Unix_error _ -> ());
        if Sys.file_exists tmp then (try Unix.unlink tmp with Unix.Unix_error _ -> ()))
      (fun () ->
        Disk_io.write_all fd (Bytes.unsafe_of_string payload) 0 (String.length payload);
        Disk_io.fsync_fd fd;
        closed := true;
        Unix.close fd;
        Unix.rename tmp path;
        Disk_io.fsync_dir dir;
        Ok ())
  with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s(%s): %s" fn path (Unix.error_message e))

let load_state ~dir =
  let path = retention_path ~dir in
  if not (Sys.file_exists path) then Ok empty_state
  else
    try decode_state (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error e -> Error e

let max_durable_checkpoint_lsn ~dir (st : Disk_store.stats) =
  Checkpoint.list ~dir
  |> List.filter (fun (c : Checkpoint.checkpoint) ->
         c.lineage = st.lineage && c.stream = st.stream
         && c.projector_version = Reconstruct.projector_version
         && c.valid_at = None)
  |> List.fold_left (fun acc (c : Checkpoint.checkpoint) -> Int64.max acc c.cursor_lsn) 0L

let plan_gc ~dir store ~policy ~verified_backup_lsn ?raft_compacted_lsn () =
  let* cur_state = load_state ~dir in
  let st = Disk_store.stats store in
  let ckpt_lsn = max_durable_checkpoint_lsn ~dir st in
  let keep_bound =
    if policy.min_keep_lsn <= 0L then 0L else Int64.pred policy.min_keep_lsn
  in
  let safe_watermark_lsn =
    let w = Int64.min (Int64.max 0L verified_backup_lsn) ckpt_lsn in
    let w =
      match raft_compacted_lsn with
      | None -> w
      | Some r -> Int64.min w (Int64.max 0L r)
    in
    Int64.min w keep_bound
  in
  let unpruned_sealed =
    Disk_store.sealed_segments store
    |> List.filter (fun (s : Disk_segment_index.t) -> not (List.mem s.id cur_state.pruned_segments))
    |> List.sort (fun (a : Disk_segment_index.t) (b : Disk_segment_index.t) -> Int.compare a.id b.id)
  in
  let active_bytes =
    match List.rev (Disk_store.segment_extents store) with [] -> 0 | b :: _ -> b
  in
  let total_segs = ref (List.length unpruned_sealed + 1) in
  let total_bytes =
    ref (List.fold_left (fun acc (s : Disk_segment_index.t) -> acc + s.bytes) active_bytes unpruned_sealed)
  in
  let exceeds_policy () =
    let over_segs =
      match policy.max_segments with Some m -> !total_segs > max 1 m | None -> false
    in
    let over_bytes =
      match policy.max_bytes with Some b -> !total_bytes > max 0 b | None -> false
    in
    over_segs || over_bytes
  in
  let rec pick acc = function
    | [] -> List.rev acc
    | (seg : Disk_segment_index.t) :: tl ->
        if exceeds_policy () && seg.last_lsn > 0L && seg.last_lsn <= safe_watermark_lsn then (
          decr total_segs;
          total_bytes := !total_bytes - seg.bytes;
          pick (seg :: acc) tl)
        else List.rev acc
  in
  let eligible_segments = pick [] unpruned_sealed in
  let bytes_reclaimable =
    List.fold_left (fun acc (s : Disk_segment_index.t) -> acc + s.bytes) 0 eligible_segments
  in
  let new_min_retained_lsn =
    match List.rev eligible_segments with
    | [] -> cur_state.min_retained_lsn
    | last :: _ -> Int64.max cur_state.min_retained_lsn (Int64.succ last.last_lsn)
  in
  Ok { eligible_segments; new_min_retained_lsn; bytes_reclaimable; safe_watermark_lsn }

let merge_sorted_unique a b = List.sort_uniq Int.compare (a @ b)

let record_pruned ~dir (p : plan) ~verified_backup_lsn ~checkpoint_lsn =
  let* cur = load_state ~dir in
  let newly_pruned = List.map (fun (s : Disk_segment_index.t) -> s.id) p.eligible_segments in
  let next =
    {
      min_retained_lsn = Int64.max cur.min_retained_lsn p.new_min_retained_lsn;
      pruned_segments = merge_sorted_unique cur.pruned_segments newly_pruned;
      verified_backup_lsn = Int64.max cur.verified_backup_lsn verified_backup_lsn;
      checkpoint_lsn = Int64.max cur.checkpoint_lsn checkpoint_lsn;
      updated_at_ms = Int64.of_float (Unix.gettimeofday () *. 1000.0);
    }
  in
  let* () = save_state ~dir next in
  Ok next

let check_coverage ~dir ~known_at =
  match load_state ~dir with
  | Error msg ->
      Error
        {
          min_retained_lsn = Int64.max_int;
          requested_known_at = known_at;
          reason = "retention state unreadable: " ^ msg;
        }
  | Ok st ->
      if st.min_retained_lsn > 0L && known_at < st.min_retained_lsn then
        Error
          {
            min_retained_lsn = st.min_retained_lsn;
            requested_known_at = known_at;
            reason =
              Printf.sprintf "requested known_at (%Ld) precedes min_retained_lsn (%Ld)" known_at
                st.min_retained_lsn;
          }
      else Ok ()

let check_retraction_target ~dir ~target_lsn =
  match load_state ~dir with
  | Error msg -> Some ("retention state unreadable: " ^ msg)
  | Ok st ->
      if st.min_retained_lsn > 0L && target_lsn < st.min_retained_lsn then
        Some
          (Printf.sprintf
             "retraction target_lsn (%Ld) precedes min_retained_lsn (%Ld); historical segment was pruned"
             target_lsn st.min_retained_lsn)
      else None
