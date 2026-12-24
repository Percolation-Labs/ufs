(* Per-segment immutable binary hint sidecar (HNT1) with sparse stride-64 LSN
   fenceposts, deduplicated winning-key locations, and targeted pread. *)

open Disk_io

type fencepost = { lsn : int64; offset : int }
type key_loc = { entity_type : string; key : string; lsn : int64; offset : int; len : int }
type frame_loc = { offset : int; len : int }

type t = {
  id : int;
  bytes : int;
  record_count : int;
  first_lsn : int64;
  last_lsn : int64;
  start_lsn : int64;
  start_crc : int32;
  last_crc : int32;
  has_bounded_validity : bool;
  has_retractions : bool;
  has_dependencies : bool;
  fenceposts : fencepost array;
  winners : key_loc array;
  retracts : frame_loc array;
}

type fence_only = { f_id : int; f_bytes : int; f_fenceposts : fencepost array }

type prefix = {
  p_id : int;
  p_bytes : int;
  p_record_count : int;
  p_first_lsn : int64;
  p_last_lsn : int64;
  p_start_lsn : int64;
  p_start_crc : int32;
  p_last_crc : int32;
  p_has_bounded_validity : bool;
  p_has_retractions : bool;
  p_has_dependencies : bool;
  p_fence : fence_only;
}

let stride = 64
let magic = "HNT2"
let path ~dir ~id = Filename.concat dir (Printf.sprintf "seg-%08d.hint" id)

let build_from_offsets ~id ~bytes ~start_lsn ~start_crc entries =
  let count = ref 0 and first_lsn = ref 0L and last_lsn = ref start_lsn and last_crc = ref start_crc in
  let has_bv = ref false and has_ret = ref false and has_dep = ref false in
  let fp_rev = ref [] and ret_rev = ref [] in
  let win_tbl : (string * string, key_loc) Hashtbl.t = Hashtbl.create 256 in
  List.iter (fun (offset, len, (f : Frame.t)) ->
      if !count = 0 then first_lsn := f.lsn;
      if !count mod stride = 0 then fp_rev := { lsn = f.lsn; offset } :: !fp_rev;
      incr count;
      last_lsn := f.lsn; last_crc := f.chain_crc;
      if Option.is_some f.valid_to_ms then has_bv := true;
      (match f.kind with
      | Frame.Retract _ -> has_ret := true; has_dep := true; ret_rev := { offset; len } :: !ret_rev
      | _ -> ());
      if f.refs <> [] then has_dep := true;
      Hashtbl.replace win_tbl (f.entity_type, f.key)
        { entity_type = f.entity_type; key = f.key; lsn = f.lsn; offset; len }) entries;
  let winners = Array.of_list (Hashtbl.fold (fun _ v acc -> v :: acc) win_tbl []) in
  { id; bytes; record_count = !count; first_lsn = !first_lsn; last_lsn = !last_lsn;
    start_lsn; start_crc; last_crc = !last_crc;
    has_bounded_validity = !has_bv; has_retractions = !has_ret; has_dependencies = !has_dep;
    fenceposts = Array.of_list (List.rev !fp_rev); winners; retracts = Array.of_list (List.rev !ret_rev) }

let add_i32 buf v =
  let b = Bytes.create 4 in Bytes.set_int32_be b 0 (Int32.of_int v); Buffer.add_bytes buf b
let add_i32_raw buf v =
  let b = Bytes.create 4 in Bytes.set_int32_be b 0 v; Buffer.add_bytes buf b
let add_i64 buf v =
  let b = Bytes.create 8 in Bytes.set_int64_be b 0 v; Buffer.add_bytes buf b
let add_str buf s = add_i32 buf (String.length s); Buffer.add_string buf s

let encode (h : t) =
  let buf = Buffer.create (256 + Array.length h.fenceposts * 12 + Array.length h.winners * 36) in
  Buffer.add_string buf magic;
  add_i32 buf h.id; add_i32 buf h.bytes; add_i32 buf h.record_count;
  add_i64 buf h.first_lsn; add_i64 buf h.last_lsn; add_i64 buf h.start_lsn;
  add_i32_raw buf h.start_crc; add_i32_raw buf h.last_crc;
  let flags = (if h.has_bounded_validity then 1 else 0) lor (if h.has_retractions then 2 else 0) lor (if h.has_dependencies then 4 else 0) in
  add_i32 buf flags;
  add_i32 buf (Array.length h.fenceposts);
  Array.iter (fun (fp : fencepost) -> add_i64 buf fp.lsn; add_i32 buf fp.offset) h.fenceposts;
  add_i32_raw buf (Crc.crc32c (Buffer.contents buf));
  add_i32 buf (Array.length h.winners);
  Array.iter (fun (w : key_loc) ->
      add_str buf w.entity_type; add_str buf w.key; add_i64 buf w.lsn; add_i32 buf w.offset; add_i32 buf w.len) h.winners;
  add_i32 buf (Array.length h.retracts);
  Array.iter (fun (r : frame_loc) -> add_i32 buf r.offset; add_i32 buf r.len) h.retracts;
  let payload = Buffer.contents buf in
  let crc_b = Bytes.create 4 in
  Bytes.set_int32_be crc_b 0 (Crc.crc32c payload);
  payload ^ Bytes.unsafe_to_string crc_b

let decode raw =
  let n = String.length raw in
  if n < 56 || String.sub raw 0 4 <> magic then Error "invalid hint header"
  else
    let body = String.sub raw 0 (n - 4) in
    let expected_crc = String.get_int32_be raw (n - 4) in
    if Crc.crc32c body <> expected_crc then Error "hint crc mismatch"
    else
      let pos = ref 4 in
      let need k = if !pos + k > n - 4 then failwith "truncated hint" in
      let rd_i32 () = need 4; let v = Int32.to_int (String.get_int32_be raw !pos) in pos := !pos + 4; v in
      let rd_i32_raw () = need 4; let v = String.get_int32_be raw !pos in pos := !pos + 4; v in
      let rd_i64 () = need 8; let v = String.get_int64_be raw !pos in pos := !pos + 8; v in
      let rd_str () = let k = rd_i32 () in if k < 0 then failwith "bad str"; need k; let s = String.sub raw !pos k in pos := !pos + k; s in
      try
        let id = rd_i32 () and bytes = rd_i32 () and record_count = rd_i32 () in
        let first_lsn = rd_i64 () and last_lsn = rd_i64 () and start_lsn = rd_i64 () in
        let start_crc = rd_i32_raw () and last_crc = rd_i32_raw () and flags = rd_i32 () in
        let n_fp = rd_i32 () in
        if n_fp < 0 then failwith "bad fp count";
        let fenceposts = Array.init n_fp (fun _ -> let lsn = rd_i64 () and offset = rd_i32 () in { lsn; offset }) in
        let p_crc = rd_i32_raw () in
        if Crc.crc32c (String.sub raw 0 (!pos - 4)) <> p_crc then failwith "hint prefix crc mismatch";
        let n_win = rd_i32 () in
        if n_win < 0 then failwith "bad win count";
        let winners = Array.init n_win (fun _ ->
            let entity_type = rd_str () and key = rd_str () and lsn = rd_i64 () and offset = rd_i32 () and len = rd_i32 () in
            { entity_type; key; lsn; offset; len }) in
        let n_ret = rd_i32 () in
        if n_ret < 0 then failwith "bad ret count";
        let retracts = Array.init n_ret (fun _ -> let offset = rd_i32 () and len = rd_i32 () in { offset; len }) in
        if !pos <> n - 4 then Error "trailing hint bytes"
        else Ok { id; bytes; record_count; first_lsn; last_lsn; start_lsn; start_crc; last_crc;
                  has_bounded_validity = (flags land 1 <> 0); has_retractions = (flags land 2 <> 0);
                  has_dependencies = (flags land 4 <> 0); fenceposts; winners; retracts }
      with Failure e -> Error e

let write ~dir h =
  let dst = path ~dir ~id:h.id in
  let tmp = Printf.sprintf "%s.tmp.%d" dst (Unix.getpid ()) in
  let data = encode h in
  let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
      write_all fd (Bytes.unsafe_of_string data) 0 (String.length data));
  Unix.rename tmp dst

let read ~dir ~id =
  let p = path ~dir ~id in
  if not (Sys.file_exists p) then Error "missing hint"
  else
    try
      let fd = Unix.openfile p [ Unix.O_RDONLY ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
          let sz = (Unix.fstat fd).Unix.st_size in
          let buf = Bytes.create sz in
          if not (read_exact_fd fd buf 0 sz) then Error "short hint read"
          else decode (Bytes.unsafe_to_string buf))
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let read_prefix ~dir ~id =
  let p = path ~dir ~id in
  if not (Sys.file_exists p) then Error "missing hint"
  else
    try
      let fd = Unix.openfile p [ Unix.O_RDONLY ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
          let hdr = Bytes.create 56 in
          if not (read_exact_fd fd hdr 0 56) then Error "short hint header"
          else if Bytes.sub_string hdr 0 4 <> magic then Error "invalid hint magic"
          else
            let g32 o = Int32.to_int (Bytes.get_int32_be hdr o) and g32r o = Bytes.get_int32_be hdr o in
            let g64 o = Bytes.get_int64_be hdr o in
            let hid = g32 4 and bytes = g32 8 and record_count = g32 12 in
            let first_lsn = g64 16 and last_lsn = g64 24 and start_lsn = g64 32 in
            let start_crc = g32r 40 and last_crc = g32r 44 and flags = g32 48 and n_fp = g32 52 in
            if n_fp < 0 || n_fp > 4_000_000 then Error "bad fp count"
            else
              let tail_len = n_fp * 12 + 4 in
              let full = Bytes.create (56 + tail_len) in
              Bytes.blit hdr 0 full 0 56;
              if not (read_exact_fd fd full 56 tail_len) then Error "short hint prefix"
              else
                let crc = Bytes.get_int32_be full (56 + n_fp * 12) in
                if Crc.crc32c (Bytes.sub_string full 0 (56 + n_fp * 12)) <> crc then Error "hint prefix crc mismatch"
                else
                  let fenceposts = Array.init n_fp (fun k ->
                      let o = 56 + k * 12 in { lsn = Bytes.get_int64_be full o; offset = Int32.to_int (Bytes.get_int32_be full (o + 8)) }) in
                  Ok { p_id = hid; p_bytes = bytes; p_record_count = record_count; p_first_lsn = first_lsn;
                       p_last_lsn = last_lsn; p_start_lsn = start_lsn; p_start_crc = start_crc; p_last_crc = last_crc;
                       p_has_bounded_validity = (flags land 1 <> 0); p_has_retractions = (flags land 2 <> 0);
                       p_has_dependencies = (flags land 4 <> 0);
                       p_fence = { f_id = hid; f_bytes = bytes; f_fenceposts = fenceposts } })
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let strip_for_ram (h : t) : fence_only = { f_id = h.id; f_bytes = h.bytes; f_fenceposts = h.fenceposts }

let fencepost_offset (fo : fence_only) ~target_lsn =
  let arr = fo.f_fenceposts in
  let n = Array.length arr in
  if n = 0 then 8
  else
    let rec bsearch lo hi =
      if lo >= hi then lo
      else let mid = lo + ((hi - lo) lsr 1) in
           if Int64.compare arr.(mid).lsn target_lsn <= 0 then bsearch (mid + 1) hi else bsearch lo mid
    in
    let idx = bsearch 0 n - 1 in
    if idx < 0 then 8 else arr.(idx).offset

let pread_frame_at ~fd ~offset ~len =
  if len < 8 || offset < 8 then Error "invalid frame loc"
  else
    try
      ignore (Unix.lseek fd offset Unix.SEEK_SET);
      let buf = Bytes.create len in
      if not (read_exact_fd fd buf 0 len) then Error "short pread"
      else
        let rec_len = Int32.to_int (Bytes.get_int32_be buf 0) in
        if rec_len <= 0 || rec_len + 8 <> len then Error "frame len mismatch"
        else
          let body = Bytes.sub_string buf 0 (4 + rec_len) in
          let crc = Bytes.get_int32_be buf (4 + rec_len) in
          if Crc.crc32c body <> crc then Error "frame crc mismatch"
          else Frame.decode_record (Bytes.sub_string buf 4 rec_len)
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
