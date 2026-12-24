(* Opt-in coarse binary centroid IVF index for sub-10ms search at 500K-5M+
   live vectors with exact bitemporal LSN bitset pre-filtering. *)

open Vector_codec

type bucket = {
  slots : int array;
  lsns : int array;
  packed : int array;
}

type t = {
  words : int;
  nlist : int;
  centroids : int array; (* flat nlist * words *)
  buckets : bucket array;
}

let nearest_centroid ~centroids ~nlist ~words ~packed ~off =
  let best_c = ref 0 and best_h = ref max_int in
  let q_off = off in
  for c = 0 to nlist - 1 do
    let c_off = c * words and acc = ref 0 in
    for w = 0 to words - 1 do
      acc := !acc + pop32 (Array.unsafe_get centroids (c_off + w) lxor Array.unsafe_get packed (q_off + w))
    done;
    if !acc < !best_h then (best_h := !acc; best_c := c)
  done;
  !best_c

let build ~nlist ~words ~packed ~n_slots ~slot_lsn =
  if nlist < 2 || n_slots < nlist * 16 then None
  else
    let k = min nlist (max 2 (n_slots / 16)) in
    let centroids = Array.make (k * words) 0 in
    let stride = max 1 (n_slots / k) in
    for c = 0 to k - 1 do
      let src = min (n_slots - 1) (c * stride) in
      Array.blit packed (src * words) centroids (c * words) words
    done;
    (* Parallel 1-pass assignment across OCaml 5 domains when large *)
    let assign_range lo hi =
      let out = Array.make (hi - lo) 0 in
      for s = lo to hi - 1 do
        out.(s - lo) <- nearest_centroid ~centroids ~nlist:k ~words ~packed ~off:(s * words)
      done;
      (lo, out)
    in
    let n_dom = if n_slots < 32_768 then 1 else min 4 (Domain.recommended_domain_count ()) in
    let assign = Array.make n_slots 0 in
    if n_dom = 1 then
      let _, a = assign_range 0 n_slots in
      Array.blit a 0 assign 0 n_slots
    else (
      let step = (n_slots + n_dom - 1) / n_dom in
      let ranges = List.init n_dom (fun d -> let lo = min n_slots (d * step) in (lo, min n_slots (lo + step))) |> List.filter (fun (l, h) -> l < h) in
      match ranges with
      | [] -> ()
      | (lo0, hi0) :: rest ->
          let hs = List.map (fun (lo, hi) -> Domain.spawn (fun () -> assign_range lo hi)) rest in
          let l0, a0 = assign_range lo0 hi0 in
          Array.blit a0 0 assign l0 (Array.length a0);
          List.iter (fun h -> let l, a = Domain.join h in Array.blit a 0 assign l (Array.length a)) hs);
    let counts = Array.make k 0 in
    for s = 0 to n_slots - 1 do counts.(assign.(s)) <- counts.(assign.(s)) + 1 done;
    let buckets =
      Array.init k (fun c ->
          let m = counts.(c) in
          { slots = Array.make m 0; lsns = Array.make m 0; packed = Array.make (m * words) 0 })
    in
    let curs = Array.make k 0 in
    for s = 0 to n_slots - 1 do
      let c = assign.(s) in
      let pos = curs.(c) in
      curs.(c) <- pos + 1;
      let b = buckets.(c) in
      b.slots.(pos) <- s;
      b.lsns.(pos) <- slot_lsn.(s);
      Array.blit packed (s * words) b.packed (pos * words) words
    done;
    Some { words; nlist = k; centroids; buckets }

let probe_buckets t ~q_bin32 ~nprobe =
  let np = min t.nlist (max 1 nprobe) in
  let scored =
    Array.init t.nlist (fun c ->
        (hamming32_at q_bin32 t.centroids (c * t.words) t.words, c))
  in
  Array.sort (fun (h1, c1) (h2, c2) -> match Int.compare h1 h2 with 0 -> Int.compare c1 c2 | d -> d) scored;
  let rec take i acc = if i < 0 then acc else take (i - 1) (snd scored.(i) :: acc) in
  take (np - 1) []

let iter_bucket t ~bucket f =
  let b = Array.unsafe_get t.buckets bucket and w = t.words in
  let slots = b.slots and lsns = b.lsns and packed = b.packed in
  let m = Array.length slots in
  for i = 0 to m - 1 do
    f ~slot:(Array.unsafe_get slots i) ~lsn:(Array.unsafe_get lsns i) ~packed ~off:(i * w)
  done

let export_flat t =
  let nlist = t.nlist and w = t.words in
  let offsets = Array.make (nlist + 1) 0 in
  for c = 0 to nlist - 1 do offsets.(c + 1) <- offsets.(c) + Array.length t.buckets.(c).slots done;
  let total = offsets.(nlist) in
  let flat_slots = Array.make total 0 and flat_packed = Array.make (total * w) 0 in
  for c = 0 to nlist - 1 do
    let b = t.buckets.(c) and base = offsets.(c) in
    let m = Array.length b.slots in
    Array.blit b.slots 0 flat_slots base m;
    Array.blit b.packed 0 flat_packed (base * w) (m * w)
  done;
  (nlist, t.centroids, offsets, flat_slots, flat_packed)
