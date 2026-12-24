(* Contiguous LSN-indexed packed binary vector matrix + opt-in coarse binary IVF. *)

open Vector_codec

type t = {
  words : int;
  max_lsn : int;
  n_slots : int;
  single_stream : string option;
  lsn_slot : int array;
  slot_rev : int64 array;
  slot_stream : string array;
  slot_type : string array;
  slot_key : string array;
  slot_field : string array;
  slot_enc : encoded_vec array;
  packed : int array;
  ivf : Vector_ivf.t option;
  slot_gen : int array;
  slot_row : Reconstruct.rel_row array;
  mutable cur_gen : int;
  mutable vis_rows : Reconstruct.rel_row list;
  mutable vis_field : string option;
  mutable vis_tail : int;
  mutable vis_slow : Reconstruct.rel_row list;
}

let dummy_row : Reconstruct.rel_row =
  { stream = ""; entity_type = ""; key = ""; epoch = 0L; rev = 0L; lsn = 0L;
    valid_from_ms = 0L; valid_to_ms = None; kind = Frame.Live; schema = "";
    author = ""; basis = []; payload = ""; refs = [] }

let build ?ivf_nlist ~pad_dims ~entry_count ~iter () =
  if entry_count < 256 then None
  else
    let max_l = ref 0 and slots = ref 0 in
    iter (fun lsn bucket ->
        if lsn > 0 && lsn <= 4_000_000 then (
          if lsn > !max_l then max_l := lsn;
          match bucket with [ (_, _, _, _, [ _ ]) ] -> incr slots | _ -> ()));
    if !slots = 0 || !max_l > max 4096 (entry_count * 4) then None
    else
      let words = Array.length (bin_to_u32 (Array.make ((pad_dims + 63) / 64) 0L)) in
      let n = !slots in
      let lsn_slot = Array.make (!max_l + 1) (-1) and slot_lsn = Array.make n 0 in
      let slot_rev = Array.make n 0L and slot_stream = Array.make n "" and slot_type = Array.make n "" in
      let slot_key = Array.make n "" and slot_field = Array.make n "" in
      let dummy = make_encoded ~bin:[||] ~int8:Bytes.empty ~scale:1.0 in
      let slot_enc = Array.make n dummy and packed = Array.make (n * words) 0 and s = ref 0 in
      let first_stream = ref None and one_stream = ref true in
      iter (fun lsn bucket ->
          if lsn > 0 && lsn <= !max_l then
            match bucket with
            | [ (stream, entity_type, key, rev, [ (field, enc) ]) ] ->
                (match !first_stream with None -> first_stream := Some stream | Some st -> if st <> stream then one_stream := false);
                let idx = !s in incr s;
                lsn_slot.(lsn) <- idx; slot_lsn.(idx) <- lsn; slot_rev.(idx) <- rev; slot_stream.(idx) <- stream;
                slot_type.(idx) <- entity_type; slot_key.(idx) <- key; slot_field.(idx) <- field;
                slot_enc.(idx) <- enc;
                Array.blit enc.bin32 0 packed (idx * words) words
            | _ -> lsn_slot.(lsn) <- -2);
      let ivf =
        match ivf_nlist with
        | Some nlist when nlist >= 2 -> Vector_ivf.build ~nlist ~words ~packed ~n_slots:n ~slot_lsn
        | _ -> None
      in
      let slot_gen = if Option.is_some ivf then Array.make n 0 else [||] in
      let slot_row = if Option.is_some ivf then Array.make n dummy_row else [||] in
      Some { words; max_lsn = !max_l; n_slots = n; single_stream = (if !one_stream then !first_stream else None);
             lsn_slot; slot_rev; slot_stream; slot_type; slot_key; slot_field; slot_enc; packed; ivf;
             slot_gen; slot_row; cur_gen = 0; vis_rows = []; vis_field = None; vis_tail = 0; vis_slow = [] }

let prepare_ivf_vis fc ~indexed_up_to_lsn ?vector_field rows =
  if rows == fc.vis_rows && fc.vis_field = vector_field && fc.cur_gen > 0 then ()
  else (
    let g = fc.cur_gen + 1 in
    let g = if g <= 0 then (Array.fill fc.slot_gen 0 fc.n_slots 0; 1) else g in
    fc.cur_gen <- g;
    let lsn_slot = fc.lsn_slot and max_lsn = fc.max_lsn in
    let slot_gen = fc.slot_gen and slot_row = fc.slot_row and slot_rev = fc.slot_rev in
    let tail = ref 0 and slow = ref [] in
    (match (fc.single_stream, vector_field) with
    | Some st, None ->
        List.iter (fun (r : Reconstruct.rel_row) ->
            if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail;
            let li = Int64.to_int r.lsn in
            if li > 0 && li <= max_lsn then
              let s = Array.unsafe_get lsn_slot li in
              if s >= 0 then (
                if Int64.equal (Array.unsafe_get slot_rev s) r.rev && String.equal r.stream st then (
                  Array.unsafe_set slot_gen s g; Array.unsafe_set slot_row s r))
              else if s = -2 then slow := r :: !slow
            else slow := r :: !slow) rows
    | _ ->
        List.iter (fun (r : Reconstruct.rel_row) ->
            if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail;
            let li = Int64.to_int r.lsn in
            if li > 0 && li <= max_lsn then
              let s = Array.unsafe_get lsn_slot li in
              if s >= 0 then (
                if Int64.equal (Array.unsafe_get slot_rev s) r.rev
                   && String.equal (Array.unsafe_get fc.slot_stream s) r.stream
                   && (match vector_field with None -> true | Some vf -> String.equal vf (Array.unsafe_get fc.slot_field s))
                then (Array.unsafe_set slot_gen s g; Array.unsafe_set slot_row s r))
              else if s = -2 then slow := r :: !slow
            else slow := r :: !slow) rows);
    fc.vis_rows <- rows; fc.vis_field <- vector_field; fc.vis_tail <- !tail; fc.vis_slow <- !slow)

let scan_ivf fc ivf ~nprobe ~indexed_up_to_lsn ~q_bin32 ?vector_field ~worst_h ~tail_count ~scored_count ~on_hit ~on_slow rows =
  prepare_ivf_vis fc ~indexed_up_to_lsn ?vector_field rows;
  tail_count := !tail_count + fc.vis_tail;
  List.iter on_slow fc.vis_slow;
  let g = fc.cur_gen and slot_gen = fc.slot_gen and slot_row = fc.slot_row and words = fc.words in
  let buckets = Vector_ivf.probe_buckets ivf ~q_bin32 ~nprobe in
  List.iter (fun b ->
      Vector_ivf.iter_bucket ivf ~bucket:b (fun ~slot ~lsn:_ ~packed ~off ->
          if Array.unsafe_get slot_gen slot = g then (
            let r = Array.unsafe_get slot_row slot in
            incr scored_count;
            let h = hamming32_at q_bin32 packed off words in
            if h <= !worst_h
               && String.equal (Array.unsafe_get fc.slot_key slot) r.key
               && String.equal (Array.unsafe_get fc.slot_type slot) r.entity_type
            then on_hit h r (Array.unsafe_get fc.slot_field slot) (Array.unsafe_get fc.slot_enc slot))))
    buckets

let scan fc ?ivf_nprobe ~indexed_up_to_lsn ~q_bin32 ?vector_field ~worst_h ~tail_count ~scored_count ~on_hit ~on_slow rows =
  match (fc.ivf, ivf_nprobe) with
  | Some ivf, Some nprobe when nprobe > 0 && List.compare_length_with rows 16_384 >= 0 ->
      scan_ivf fc ivf ~nprobe ~indexed_up_to_lsn ~q_bin32 ?vector_field ~worst_h ~tail_count ~scored_count ~on_hit ~on_slow rows
  | _ ->
      let lsn_slot = fc.lsn_slot and max_lsn = fc.max_lsn and words = fc.words and packed = fc.packed in
      let slot_rev = fc.slot_rev and slot_field = fc.slot_field and slot_enc = fc.slot_enc in
      match (fc.single_stream, vector_field) with
      | Some st, None ->
          List.iter (fun (r : Reconstruct.rel_row) ->
              if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail_count;
              let li = Int64.to_int r.lsn in
              if li > 0 && li <= max_lsn then
                let s = Array.unsafe_get lsn_slot li in
                if s >= 0 then (
                  if Int64.equal (Array.unsafe_get slot_rev s) r.rev && String.equal r.stream st then (
                    incr scored_count;
                    let h = hamming32_at q_bin32 packed (s * words) words in
                    if h <= !worst_h
                       && String.equal (Array.unsafe_get fc.slot_key s) r.key
                       && String.equal (Array.unsafe_get fc.slot_type s) r.entity_type
                    then on_hit h r (Array.unsafe_get slot_field s) (Array.unsafe_get slot_enc s)))
                else if s = -2 then on_slow r
              else on_slow r) rows
      | _ ->
          List.iter (fun (r : Reconstruct.rel_row) ->
              if Int64.compare r.lsn indexed_up_to_lsn > 0 then incr tail_count;
              let li = Int64.to_int r.lsn in
              if li > 0 && li <= max_lsn then
                let s = Array.unsafe_get lsn_slot li in
                if s >= 0 then (
                  if Int64.equal (Array.unsafe_get slot_rev s) r.rev
                     && String.equal (Array.unsafe_get fc.slot_key s) r.key
                     && String.equal (Array.unsafe_get fc.slot_type s) r.entity_type
                     && String.equal (Array.unsafe_get fc.slot_stream s) r.stream
                  then
                    let field = Array.unsafe_get slot_field s in
                    if match vector_field with None -> true | Some vf -> String.equal vf field then (
                      incr scored_count;
                      let h = hamming32_at q_bin32 packed (s * words) words in
                      if h <= !worst_h then on_hit h r field (Array.unsafe_get slot_enc s)))
                else if s = -2 then on_slow r
              else on_slow r) rows
