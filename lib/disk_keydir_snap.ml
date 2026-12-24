(* Clean-head derived keydir.snap (KD1) sidecar with 8-domain parallel frame
   decoding for sub-200 ms 5M-frame tiered restarts. *)

open Disk_io

type retry_entry = {
  req_id : string;
  pdigest : string;
  epoch : int64;
  lsn : int64;
  rev : int64;
  commit_ts_ms : int64;
}

type t = {
  lineage : string;
  stream : string;
  snap_lsn : int64;
  snap_crc : int32;
  total_records : int;
  has_bounded_validity : bool;
  has_dependencies : bool;
  extents : int list;
  seg_tails : (int64 * int32) array;
  active_fenceposts : Disk_segment_hint.fencepost array;
  key_frames : Frame.t array;
  retract_frames : Frame.t array;
  retry_entries : retry_entry array;
}

let magic = "KD2\000"
let path ~dir = Filename.concat dir "keydir.snap"

let add_i32 buf v = let b = Bytes.create 4 in Bytes.set_int32_be b 0 (Int32.of_int v); Buffer.add_bytes buf b
let add_i32r buf v = let b = Bytes.create 4 in Bytes.set_int32_be b 0 v; Buffer.add_bytes buf b
let add_i64 buf v = let b = Bytes.create 8 in Bytes.set_int64_be b 0 v; Buffer.add_bytes buf b
let add_str buf s = add_i32 buf (String.length s); Buffer.add_string buf s

let map_parallel_slices ~n_items f =
  let n_dom = if n_items < 2048 then 1 else min 8 (Domain.recommended_domain_count ()) in
  if n_dom <= 1 then [| f 0 n_items |]
  else
    let step = (n_items + n_dom - 1) / n_dom in
    let ranges = List.init n_dom (fun d -> let lo = min n_items (d * step) in (lo, min n_items (lo + step)))
                 |> List.filter (fun (l, h) -> l < h) in
    match ranges with
    | [] -> [||]
    | (l0, h0) :: rest ->
        let hs = List.map (fun (l, h) -> Domain.spawn (fun () -> f l h)) rest in
        let r0 = f l0 h0 in
        Array.of_list (r0 :: List.map Domain.join hs)

let encode (s : t) =
  let enc_chunks = map_parallel_slices ~n_items:(Array.length s.key_frames) (fun lo hi ->
      let b = Buffer.create ((hi - lo) * 220) in
      for i = lo to hi - 1 do add_str b (Frame.encode_record s.key_frames.(i)) done;
      Buffer.contents b) in
  let buf = Buffer.create (1024 + Array.length s.key_frames * 200 + Array.length s.retry_entries * 96) in
  Buffer.add_string buf magic;
  add_str buf s.lineage; add_str buf s.stream;
  add_i64 buf s.snap_lsn; add_i32r buf s.snap_crc; add_i32 buf s.total_records;
  let flags = (if s.has_bounded_validity then 1 else 0) lor (if s.has_dependencies then 2 else 0) in
  add_i32 buf flags;
  add_i32 buf (List.length s.extents);
  List.iter (add_i32 buf) s.extents;
  add_i32 buf (Array.length s.seg_tails);
  Array.iter (fun (lsn, crc) -> add_i64 buf lsn; add_i32r buf crc) s.seg_tails;
  add_i32 buf (Array.length s.active_fenceposts);
  Array.iter (fun (fp : Disk_segment_hint.fencepost) -> add_i64 buf fp.lsn; add_i32 buf fp.offset) s.active_fenceposts;
  add_i32 buf (Array.length s.key_frames);
  Array.iter (Buffer.add_string buf) enc_chunks;
  add_i32 buf (Array.length s.retract_frames);
  Array.iter (fun f -> add_str buf (Frame.encode_record f)) s.retract_frames;
  add_i32 buf (Array.length s.retry_entries);
  Array.iter (fun r ->
      add_str buf r.req_id; add_str buf r.pdigest;
      add_i64 buf r.epoch; add_i64 buf r.lsn; add_i64 buf r.rev; add_i64 buf r.commit_ts_ms) s.retry_entries;
  let body = Buffer.contents buf in
  let crc_b = Bytes.create 4 in
  Bytes.set_int32_be crc_b 0 (Crc.crc32c body);
  body ^ Bytes.unsafe_to_string crc_b

let decode raw =
  let n = String.length raw in
  if n < 32 || String.sub raw 0 4 <> magic then Error "invalid keydir.snap header"
  else
    let expected_crc = String.get_int32_be raw (n - 4) in
    if Crc.crc32c_sub raw 0 (n - 4) <> expected_crc then Error "keydir.snap crc mismatch"
    else
      let pos = ref 4 and limit = n - 4 in
      let need k = if !pos + k > limit then failwith "truncated keydir.snap" in
      let rd_i32 () = need 4; let v = Int32.to_int (String.get_int32_be raw !pos) in pos := !pos + 4; v in
      let rd_i32r () = need 4; let v = String.get_int32_be raw !pos in pos := !pos + 4; v in
      let rd_i64 () = need 8; let v = String.get_int64_be raw !pos in pos := !pos + 8; v in
      let rd_str () = let k = rd_i32 () in if k < 0 then failwith "bad str"; need k; let s = String.sub raw !pos k in pos := !pos + k; s in
      try
        let lineage = rd_str () and stream = rd_str () in
        let snap_lsn = rd_i64 () and snap_crc = rd_i32r () and total_records = rd_i32 () and flags = rd_i32 () in
        let n_ext = rd_i32 () in
        let extents = List.init n_ext (fun _ -> rd_i32 ()) in
        let n_tails = rd_i32 () in
        let seg_tails = Array.init n_tails (fun _ -> let l = rd_i64 () and c = rd_i32r () in (l, c)) in
        let n_afp = rd_i32 () in
        let active_fenceposts = Array.init n_afp (fun _ ->
            let lsn = rd_i64 () and offset = rd_i32 () in ({ Disk_segment_hint.lsn; offset })) in
        let n_keys = rd_i32 () in
        (* Scan frame slice offsets first, then decode all Frame.t in parallel across 8 domains! *)
        let key_slices = Array.init n_keys (fun _ ->
            let k = rd_i32 () in if k < 0 then failwith "bad frame len"; need k;
            let o = !pos in pos := o + k; (o, k)) in
        let n_ret = rd_i32 () in
        let retract_frames = Array.init n_ret (fun _ ->
            match Frame.decode_record (rd_str ()) with Ok f -> f | Error e -> failwith e) in
        let n_retry = rd_i32 () in
        let retry_entries = Array.init n_retry (fun _ ->
            let req_id = rd_str () and pdigest = rd_str () in
            let epoch = rd_i64 () and lsn = rd_i64 () and rev = rd_i64 () and commit_ts_ms = rd_i64 () in
            { req_id; pdigest; epoch; lsn; rev; commit_ts_ms }) in
        if !pos <> limit then Error "trailing bytes in keydir.snap"
        else
          let decoded_chunks = map_parallel_slices ~n_items:n_keys (fun lo hi ->
              Array.init (hi - lo) (fun idx ->
                  let o, k = key_slices.(lo + idx) in
                  match Frame.decode_record (String.sub raw o k) with Ok f -> f | Error e -> failwith e)) in
          let key_frames = Array.concat (Array.to_list decoded_chunks) in
          Ok { lineage; stream; snap_lsn; snap_crc; total_records;
               has_bounded_validity = (flags land 1 <> 0); has_dependencies = (flags land 2 <> 0);
               extents; seg_tails; active_fenceposts; key_frames; retract_frames; retry_entries }
      with Failure e -> Error e

let write ~dir s =
  let dst = path ~dir in
  let tmp = Printf.sprintf "%s.tmp.%d" dst (Unix.getpid ()) in
  let data = encode s in
  let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
      write_all fd (Bytes.unsafe_of_string data) 0 (String.length data);
      fsync_fd fd);
  Unix.rename tmp dst; fsync_dir dir

let read ~dir =
  let p = path ~dir in
  if not (Sys.file_exists p) then Error "missing keydir.snap"
  else
    try
      let fd = Unix.openfile p [ Unix.O_RDONLY ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
          let sz = (Unix.fstat fd).Unix.st_size in
          let buf = Bytes.create sz in
          if not (read_exact_fd fd buf 0 sz) then Error "short keydir.snap read"
          else decode (Bytes.unsafe_to_string buf))
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let remove ~dir =
  let p = path ~dir in
  if Sys.file_exists p then try Unix.unlink p with _ -> ()

let write_from_tables ~dir ~lineage ~stream ~snap_lsn ~snap_crc ~total_records
    ~has_bounded_validity ~has_dependencies ~extents ~seg_tails ~active_fenceposts
    ~keydir ~retracts_by_target ~retry_order ~retry_lookup =
  let key_frames = Array.of_list (Hashtbl.fold (fun _ f acc -> f :: acc) keydir []) in
  let retract_frames = Array.of_list (Hashtbl.fold (fun _ fs acc -> List.rev_append fs acc) retracts_by_target []) in
  let retry_rev = ref [] in
  Queue.iter (fun req_id ->
      match retry_lookup req_id with
      | None -> ()
      | Some (pdigest, epoch, lsn, rev, commit_ts_ms) ->
          retry_rev := { req_id; pdigest; epoch; lsn; rev; commit_ts_ms } :: !retry_rev) retry_order;
  write ~dir { lineage; stream; snap_lsn; snap_crc; total_records; has_bounded_validity; has_dependencies;
               extents; seg_tails; active_fenceposts; key_frames; retract_frames; retry_entries = Array.of_list (List.rev !retry_rev) }

let apply_to_tables ~stream ~keydir ~retracts_by_target ~retry_order ~on_retry snap =
  Array.iter (fun (f : Frame.t) ->
      Hashtbl.replace keydir (Frame.composite_key ~stream ~entity_type:f.entity_type ~key:f.key) f) snap.key_frames;
  Array.iter (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn ->
          let xs = Option.value (Hashtbl.find_opt retracts_by_target target_lsn) ~default:[] in
          Hashtbl.replace retracts_by_target target_lsn (f :: xs)
      | _ -> ()) snap.retract_frames;
  Array.iter (fun r -> Queue.push r.req_id retry_order; on_retry r) snap.retry_entries

let map_parallel ?(max_domains = 8) (arr : 'a array) (f : int -> 'a -> 'b) : 'b array =
  let n = Array.length arr in
  let n_dom = if n < 2 then 1 else max 1 (min max_domains (min n (Domain.recommended_domain_count ()))) in
  if n_dom = 1 then Array.mapi f arr
  else
    let step = (n + n_dom - 1) / n_dom in
    let ranges = List.init n_dom (fun d -> let lo = min n (d * step) in (lo, min n (lo + step))) |> List.filter (fun (l, h) -> l < h) in
    let run_range (lo, hi) = Array.init (hi - lo) (fun k -> f (lo + k) arr.(lo + k)) in
    match ranges with [] -> [||]
    | r0 :: rest -> let hs = List.map (fun r -> Domain.spawn (fun () -> run_range r)) rest in Array.concat (run_range r0 :: List.map Domain.join hs)
