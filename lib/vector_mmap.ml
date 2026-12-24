(* Read-only immutable Bigarray (Unix.map_file) vector + IVF sidecar (VMAP1).
   64 KiB section alignment guarantees portability across 4K, 16K, and 64K pages. *)

open Bigarray
open Vector_codec

type i32_ba = (int32, int32_elt, c_layout) Array1.t
type i64_ba = (int64, int64_elt, c_layout) Array1.t
type f32_ba = (float, float32_elt, c_layout) Array1.t
type u8_ba = (char, int8_unsigned_elt, c_layout) Array1.t
type ivf_ro = { centroids : i32_ba; offsets : i32_ba; slots : i32_ba; packed : i32_ba }

type t = {
  model_id : string; dims : int; pad_dims : int; words : int; n_slots : int; max_lsn : int; nlist : int;
  source_size : int64; indexed_up_to_lsn : int64;
  lsn_slot : i32_ba; slot_rev : i64_ba; packed : i32_ba; int8_data : u8_ba; scales : f32_ba;
  str_offs : i32_ba; str_blob : u8_ba; ivf : ivf_ro option;
  mutable slot_gen : int array; mutable slot_row : Reconstruct.rel_row array; mutable cur_gen : int;
  mutable vis_rows : Reconstruct.rel_row list; mutable vis_field : string option; mutable vis_ver : int;
  mutable vis_tail : int; mutable vis_slow : Reconstruct.rel_row list;
}

let magic = "VMAP1\000\000\000"
let align = 65_536
let align_up n = ((n + align - 1) / align) * align
let mmap_path_of p = p ^ ".vmap"
let model_id t = t.model_id
let dims t = t.dims
let pad_dims t = t.pad_dims
let n_slots t = t.n_slots
let nlist t = t.nlist
let source_size t = t.source_size
let indexed_up_to_lsn t = t.indexed_up_to_lsn

let dummy_row : Reconstruct.rel_row =
  { stream = ""; entity_type = ""; key = ""; epoch = 0L; rev = 0L; lsn = 0L;
    valid_from_ms = 0L; valid_to_ms = None; kind = Frame.Live; schema = "";
    author = ""; basis = []; payload = ""; refs = [] }

let ba_eq_str (blob : u8_ba) off len s =
  String.length s = len &&
  let rec loop i = i = len || (Array1.unsafe_get blob (off + i) = String.unsafe_get s i && loop (i + 1)) in
  loop 0

let slot_str_eq t s which expected =
  let base = s * 4 + which in
  let off = Int32.to_int (Array1.unsafe_get t.str_offs base) in
  ba_eq_str t.str_blob off (Int32.to_int (Array1.unsafe_get t.str_offs (base + 1)) - off) expected

let slot_str_get t s which =
  let base = s * 4 + which in
  let off = Int32.to_int (Array1.unsafe_get t.str_offs base) in
  let len = Int32.to_int (Array1.unsafe_get t.str_offs (base + 1)) - off in
  String.init len (fun i -> Array1.unsafe_get t.str_blob (off + i))

let hamming32_ba (q : int array) (ba : i32_ba) off words =
  if words = 8 then
    pop32 (Array.unsafe_get q 0 lxor Int32.to_int (Array1.unsafe_get ba off))
    + pop32 (Array.unsafe_get q 1 lxor Int32.to_int (Array1.unsafe_get ba (off + 1)))
    + pop32 (Array.unsafe_get q 2 lxor Int32.to_int (Array1.unsafe_get ba (off + 2)))
    + pop32 (Array.unsafe_get q 3 lxor Int32.to_int (Array1.unsafe_get ba (off + 3)))
    + pop32 (Array.unsafe_get q 4 lxor Int32.to_int (Array1.unsafe_get ba (off + 4)))
    + pop32 (Array.unsafe_get q 5 lxor Int32.to_int (Array1.unsafe_get ba (off + 5)))
    + pop32 (Array.unsafe_get q 6 lxor Int32.to_int (Array1.unsafe_get ba (off + 6)))
    + pop32 (Array.unsafe_get q 7 lxor Int32.to_int (Array1.unsafe_get ba (off + 7)))
  else
    let acc = ref 0 in
    for i = 0 to words - 1 do acc := !acc + pop32 (Array.unsafe_get q i lxor Int32.to_int (Array1.unsafe_get ba (off + i))) done;
    !acc

let dot_int8_slot t ~q_unit ~slot =
  let dims = t.dims and base = slot * t.dims and data = t.int8_data and acc = ref 0.0 in
  for i = 0 to dims - 1 do
    let b = Char.code (Array1.unsafe_get data (base + i)) in
    acc := !acc +. (Array.unsafe_get q_unit i *. float_of_int (if b >= 128 then b - 256 else b))
  done;
  !acc *. Array1.unsafe_get t.scales slot

let section_layout ~dims ~words ~n_slots ~max_lsn ~nlist ~blob_len =
  let p0 = align in
  let p1 = align_up (p0 + (max_lsn + 1) * 4) in
  let p2 = align_up (p1 + n_slots * 8) in
  let p3 = align_up (p2 + n_slots * words * 4) in
  let p4 = align_up (p3 + n_slots * dims) in
  let p5 = align_up (p4 + n_slots * 4) in
  let p6 = align_up (p5 + (n_slots * 4 + 1) * 4) in
  let p7 = align_up (p6 + max 1 blob_len) in
  if nlist >= 2 then
    let p8 = align_up (p7 + nlist * words * 4) in
    let p9 = align_up (p8 + (nlist + 1) * 4) in
    let p10 = align_up (p9 + n_slots * 4) in
    (p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p10 + n_slots * words * 4)
  else (p0, p1, p2, p3, p4, p5, p6, p7, p7, p7, p7, p7)

let map_ro fd ~pos kind len =
  array1_of_genarray (Unix.map_file fd ~pos:(Int64.of_int pos) kind c_layout false [| len |])

let open_ro ~path =
  if not (Sys.file_exists path) then Error "missing vmap"
  else
    try
      let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
          let fsize = (Unix.fstat fd).Unix.st_size and hdr = Bytes.create 256 in
          if fsize < 256 || not (Disk_io.read_exact_fd fd hdr 0 256) then Error "vmap header short"
          else if Bytes.sub_string hdr 0 8 <> magic || Crc.crc32c (Bytes.sub_string hdr 0 252) <> Bytes.get_int32_be hdr 252 then Error "vmap header invalid"
          else
            let g32 o = Int32.to_int (Bytes.get_int32_be hdr o) and g64 o = Bytes.get_int64_be hdr o in
            let source_size = g64 8 and indexed_up_to_lsn = g64 16 in
            let dims = g32 24 and pad_dims = g32 28 and words = g32 32 in
            let n_slots = g32 36 and max_lsn = g32 40 and nlist = g32 44 and blob_len = g32 48 and mlen = g32 52 in
            if mlen <= 0 || mlen > 180 || n_slots <= 0 || dims <= 0 then Error "invalid vmap metadata"
            else
              let model_id = Bytes.sub_string hdr 56 mlen in
              let p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, total = section_layout ~dims ~words ~n_slots ~max_lsn ~nlist ~blob_len in
              if fsize < total then Error "truncated vmap file"
              else
                let ivf =
                  if nlist >= 2 then
                    Some { centroids = map_ro fd ~pos:p7 int32 (nlist * words); offsets = map_ro fd ~pos:p8 int32 (nlist + 1);
                           slots = map_ro fd ~pos:p9 int32 n_slots; packed = map_ro fd ~pos:p10 int32 (n_slots * words) }
                  else None
                in
                Ok { model_id; dims; pad_dims; words; n_slots; max_lsn; nlist; source_size; indexed_up_to_lsn;
                     lsn_slot = map_ro fd ~pos:p0 int32 (max_lsn + 1); slot_rev = map_ro fd ~pos:p1 int64 n_slots;
                     packed = map_ro fd ~pos:p2 int32 (n_slots * words); int8_data = map_ro fd ~pos:p3 char (n_slots * dims);
                     scales = map_ro fd ~pos:p4 float32 n_slots; str_offs = map_ro fd ~pos:p5 int32 (n_slots * 4 + 1);
                     str_blob = map_ro fd ~pos:p6 char (max 1 blob_len); ivf;
                     slot_gen = [||]; slot_row = [||]; cur_gen = 0; vis_rows = []; vis_field = None; vis_ver = -1; vis_tail = 0; vis_slow = [] })
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let save ~path ~source_size ~model_id ~dims ~pad_dims ~indexed_up_to_lsn ?ivf_nlist ~entry_count ~iter () =
  if entry_count <= 0 || String.length model_id > 180 then Error "empty or invalid space for vmap"
  else
    let max_l = ref 0 and slots = ref 0 and blob_len = ref 0 in
    iter (fun lsn bucket ->
        if lsn > 0 && lsn <= 8_000_000 then (
          if lsn > !max_l then max_l := lsn;
          match bucket with [ (st, et, k, _, [ (fld, _) ]) ] ->
            incr slots; blob_len := !blob_len + String.length st + String.length et + String.length k + String.length fld | _ -> ()));
    let n = !slots and max_lsn = !max_l in
    if n = 0 || max_lsn > max 4096 (entry_count * 4) then Error "space unsuitable for dense vmap"
    else
      let words = Array.length (bin_to_u32 (Array.make ((pad_dims + 63) / 64) 0L)) in
      let ivf_data =
        match ivf_nlist with
        | Some nl when nl >= 2 ->
            let packed_ml = Array.make (n * words) 0 and slot_lsn = Array.make n 0 and s = ref 0 in
            iter (fun lsn bucket -> if lsn > 0 && lsn <= max_lsn then match bucket with
                | [ (_, _, _, _, [ (_, enc) ]) ] -> let idx = !s in incr s; slot_lsn.(idx) <- lsn; Array.blit enc.bin32 0 packed_ml (idx * words) words | _ -> ());
            Option.map Vector_ivf.export_flat (Vector_ivf.build ~nlist:nl ~words ~packed:packed_ml ~n_slots:n ~slot_lsn)
        | _ -> None
      in
      let nlist = match ivf_data with Some (nl, _, _, _, _) -> nl | None -> 0 in
      let p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, total = section_layout ~dims ~words ~n_slots:n ~max_lsn ~nlist ~blob_len:!blob_len in
      let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
      try
        let fd = Unix.openfile tmp [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
        Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
            Disk_io.ftruncate_fd fd total;
            let map_rw pos kind len = array1_of_genarray (Unix.map_file fd ~pos:(Int64.of_int pos) kind c_layout true [| len |]) in
            let ba_lsn = map_rw p0 int32 (max_lsn + 1) and ba_rev = map_rw p1 int64 n in
            let ba_pk = map_rw p2 int32 (n * words) and ba_i8 = map_rw p3 char (n * dims) in
            let ba_sc = map_rw p4 float32 n and ba_so = map_rw p5 int32 (n * 4 + 1) and ba_sb = map_rw p6 char (max 1 !blob_len) in
            Array1.fill ba_lsn (-1l);
            let s = ref 0 and bpos = ref 0 in
            let put_str str = let l = String.length str in for i = 0 to l - 1 do Array1.unsafe_set ba_sb (!bpos + i) (String.unsafe_get str i) done; bpos := !bpos + l in
            iter (fun lsn bucket ->
                if lsn > 0 && lsn <= max_lsn then match bucket with
                | [ (st, et, k, rev, [ (fld, enc) ]) ] ->
                    let idx = !s in incr s;
                    Array1.unsafe_set ba_lsn lsn (Int32.of_int idx); Array1.unsafe_set ba_rev idx rev;
                    for w = 0 to words - 1 do Array1.unsafe_set ba_pk (idx * words + w) (Int32.of_int enc.bin32.(w)) done;
                    for d = 0 to dims - 1 do Array1.unsafe_set ba_i8 (idx * dims + d) (Bytes.unsafe_get enc.int8 d) done;
                    Array1.unsafe_set ba_sc idx enc.scale;
                    Array1.unsafe_set ba_so (idx * 4) (Int32.of_int !bpos); put_str st;
                    Array1.unsafe_set ba_so (idx * 4 + 1) (Int32.of_int !bpos); put_str et;
                    Array1.unsafe_set ba_so (idx * 4 + 2) (Int32.of_int !bpos); put_str k;
                    Array1.unsafe_set ba_so (idx * 4 + 3) (Int32.of_int !bpos); put_str fld
                | _ -> Array1.unsafe_set ba_lsn lsn (-2l));
            Array1.unsafe_set ba_so (n * 4) (Int32.of_int !bpos);
            (match ivf_data with None -> () | Some (nl, cents, offs, fslots, fpk) ->
              let bc = map_rw p7 int32 (nl * words) and bo = map_rw p8 int32 (nl + 1) in
              let bs = map_rw p9 int32 n and bp = map_rw p10 int32 (n * words) in
              for i = 0 to nl * words - 1 do Array1.unsafe_set bc i (Int32.of_int cents.(i)) done;
              for i = 0 to nl do Array1.unsafe_set bo i (Int32.of_int offs.(i)) done;
              for i = 0 to n - 1 do Array1.unsafe_set bs i (Int32.of_int fslots.(i)) done;
              for i = 0 to n * words - 1 do Array1.unsafe_set bp i (Int32.of_int fpk.(i)) done);
            let hdr = Bytes.make 256 '\000' in
            Bytes.blit_string magic 0 hdr 0 8; Bytes.set_int64_be hdr 8 source_size; Bytes.set_int64_be hdr 16 indexed_up_to_lsn;
            Bytes.set_int32_be hdr 24 (Int32.of_int dims); Bytes.set_int32_be hdr 28 (Int32.of_int pad_dims);
            Bytes.set_int32_be hdr 32 (Int32.of_int words); Bytes.set_int32_be hdr 36 (Int32.of_int n);
            Bytes.set_int32_be hdr 40 (Int32.of_int max_lsn); Bytes.set_int32_be hdr 44 (Int32.of_int nlist);
            Bytes.set_int32_be hdr 48 (Int32.of_int !blob_len); Bytes.set_int32_be hdr 52 (Int32.of_int (String.length model_id));
            Bytes.blit_string model_id 0 hdr 56 (String.length model_id);
            Bytes.set_int32_be hdr 252 (Crc.crc32c (Bytes.sub_string hdr 0 252));
            ignore (Unix.lseek fd 0 Unix.SEEK_SET); Disk_io.write_all fd hdr 0 256; Disk_io.fsync_fd fd);
        Unix.rename tmp path; open_ro ~path
      with exn -> (try Unix.unlink tmp with _ -> ()); Error (Printexc.to_string exn)

let prepare_vis t ~delta_ver ~indexed_up_to_lsn ?vector_field ~is_overridden rows =
  if rows == t.vis_rows && t.vis_field = vector_field && t.vis_ver = delta_ver && t.cur_gen > 0 then ()
  else (
    if Array.length t.slot_gen = 0 then (t.slot_gen <- Array.make t.n_slots 0; t.slot_row <- Array.make t.n_slots dummy_row);
    let g = let n = t.cur_gen + 1 in if n <= 0 then (Array.fill t.slot_gen 0 t.n_slots 0; 1) else n in
    t.cur_gen <- g;
    let tail = ref 0 and slow = ref [] and max_lsn = t.max_lsn and lsn_slot = t.lsn_slot and slot_rev = t.slot_rev in
    List.iter (fun (r : Reconstruct.rel_row) ->
        if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail;
        let li = Int64.to_int r.lsn in
        if is_overridden li then slow := r :: !slow
        else if li > 0 && li <= max_lsn then
          let s = Int32.to_int (Array1.unsafe_get lsn_slot li) in
          if s >= 0 then (
            if Int64.equal (Array1.unsafe_get slot_rev s) r.rev
               && (match vector_field with None -> true | Some vf -> slot_str_eq t s 3 vf)
            then (Array.unsafe_set t.slot_gen s g; Array.unsafe_set t.slot_row s r))
          else if s = -2 then slow := r :: !slow
        else slow := r :: !slow) rows;
    t.vis_rows <- rows; t.vis_field <- vector_field; t.vis_ver <- delta_ver; t.vis_tail <- !tail; t.vis_slow <- !slow)

let scan t ?ivf_nprobe ~delta_ver ~indexed_up_to_lsn ~q_bin32 ?vector_field ~is_overridden ~worst_h ~tail_count ~scored_count ~on_hit ~on_slow rows =
  match (t.ivf, ivf_nprobe) with
  | Some ivf, Some nprobe when nprobe > 0 && List.compare_length_with rows 16_384 >= 0 ->
      prepare_vis t ~delta_ver ~indexed_up_to_lsn ?vector_field ~is_overridden rows;
      tail_count := !tail_count + t.vis_tail; List.iter on_slow t.vis_slow;
      let g = t.cur_gen and slot_gen = t.slot_gen and slot_row = t.slot_row and w = t.words in
      let scored = Array.init t.nlist (fun c -> (hamming32_ba q_bin32 ivf.centroids (c * w) w, c)) in
      Array.sort (fun (h1, c1) (h2, c2) -> match Int.compare h1 h2 with 0 -> Int.compare c1 c2 | d -> d) scored;
      for bi = 0 to min t.nlist nprobe - 1 do
        let c = snd scored.(bi) in
        let lo = Int32.to_int (Array1.unsafe_get ivf.offsets c) and hi = Int32.to_int (Array1.unsafe_get ivf.offsets (c + 1)) in
        for pos = lo to hi - 1 do
          let s = Int32.to_int (Array1.unsafe_get ivf.slots pos) in
          if Array.unsafe_get slot_gen s = g then (
            let r = Array.unsafe_get slot_row s in
            incr scored_count;
            let h = hamming32_ba q_bin32 ivf.packed (pos * w) w in
            if h <= !worst_h && slot_str_eq t s 2 r.key && slot_str_eq t s 1 r.entity_type && slot_str_eq t s 0 r.stream then
              on_hit h r (slot_str_get t s 3) s)
        done
      done
  | _ ->
      let max_lsn = t.max_lsn and lsn_slot = t.lsn_slot and slot_rev = t.slot_rev and pk = t.packed and w = t.words in
      List.iter (fun (r : Reconstruct.rel_row) ->
          if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail_count;
          let li = Int64.to_int r.lsn in
          if is_overridden li then on_slow r
          else if li > 0 && li <= max_lsn then
            let s = Int32.to_int (Array1.unsafe_get lsn_slot li) in
            if s >= 0 then (
              if Int64.equal (Array1.unsafe_get slot_rev s) r.rev
                 && (match vector_field with None -> true | Some vf -> slot_str_eq t s 3 vf)
              then (
                incr scored_count;
                let h = hamming32_ba q_bin32 pk (s * w) w in
                if h <= !worst_h && slot_str_eq t s 2 r.key && slot_str_eq t s 1 r.entity_type && slot_str_eq t s 0 r.stream then
                  on_hit h r (slot_str_get t s 3) s))
            else if s = -2 then on_slow r
          else on_slow r) rows

let rank_row t ~q_unit ?vector_field ~stream ~entity_type ~key ~rev ~lsn () =
  let li = Int64.to_int lsn in
  if li <= 0 || li > t.max_lsn then None
  else
    let s = Int32.to_int (Array1.unsafe_get t.lsn_slot li) in
    if s >= 0 && Int64.equal (Array1.unsafe_get t.slot_rev s) rev
       && slot_str_eq t s 0 stream && slot_str_eq t s 1 entity_type && slot_str_eq t s 2 key
       && (match vector_field with None -> true | Some vf -> slot_str_eq t s 3 vf)
    then Some (dot_int8_slot t ~q_unit ~slot:s, slot_str_get t s 3)
    else None
