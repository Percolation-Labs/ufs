(* Contiguous LSN-indexed packed binary vector matrix for exact Stage-1 scans. *)

open Vector_codec

type t = {
  words : int;
  max_lsn : int;
  single_stream : string option;
  lsn_slot : int array;
  slot_rev : int64 array;
  slot_stream : string array;
  slot_type : string array;
  slot_key : string array;
  slot_field : string array;
  slot_enc : encoded_vec array;
  packed : int array;
}

let build ~pad_dims ~entry_count ~iter =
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
      let lsn_slot = Array.make (!max_l + 1) (-1) in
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
                lsn_slot.(lsn) <- idx; slot_rev.(idx) <- rev; slot_stream.(idx) <- stream;
                slot_type.(idx) <- entity_type; slot_key.(idx) <- key; slot_field.(idx) <- field;
                slot_enc.(idx) <- enc;
                Array.blit enc.bin32 0 packed (idx * words) words
            | _ -> lsn_slot.(lsn) <- -2);
      Some { words; max_lsn = !max_l; single_stream = (if !one_stream then !first_stream else None);
             lsn_slot; slot_rev; slot_stream; slot_type; slot_key; slot_field; slot_enc; packed }

let scan fc ~indexed_up_to_lsn ~q_bin32 ?vector_field ~worst_h ~tail_count ~scored_count ~on_hit ~on_slow rows =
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
