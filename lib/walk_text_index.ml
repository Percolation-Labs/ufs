(* Lazy immutable inverted token index for sub-millisecond bitemporal keyword
   search and exact per-type prefix-filtered semantic candidate retrieval. *)

module Int_tbl = Hashtbl.Make (struct
  type t = int
  let equal = Int.equal
  let hash (x : int) = (x lxor (x lsr 16)) land max_int
end)

type t = {
  rows : Reconstruct.rel_row array;
  sem_counts : int array;
  sem_all : (string, int array) Hashtbl.t;
  sem_by_type : (string, (string, int array) Hashtbl.t) Hashtbl.t;
  kw_postings : (string, int array) Hashtbl.t;
  alpha_keys : string array;
  all_keys : string array;
}

let ascii_lower c = if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c
let is_alnum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

let has_alpha s =
  let n = String.length s in
  let rec loop i = i < n && (let c = String.unsafe_get s i in (c >= 'a' && c <= 'z') || loop (i + 1)) in
  loop 0

let emit_alnum_tokens ~emit s start len =
  let buf = Buffer.create 24 in
  let flush () = if Buffer.length buf >= 2 then emit (Buffer.contents buf); Buffer.clear buf in
  for i = start to start + len - 1 do
    let c = String.unsafe_get s i in
    if is_alnum c then Buffer.add_char buf (ascii_lower c) else flush ()
  done;
  flush ()

(* Zero-AST streaming JSON leaf-value tokenizer: skips object keys ("k":). *)
let emit_json_value_tokens ~emit payload =
  let n = String.length payload and i = ref 0 in
  let skip_ws () =
    while !i < n && (let c = String.unsafe_get payload !i in c = ' ' || c = '\t' || c = '\n' || c = '\r') do incr i done
  in
  skip_ws ();
  if !i >= n || (let c = String.unsafe_get payload !i in c <> '{' && c <> '[') then
    emit_alnum_tokens ~emit payload 0 n
  else
    while !i < n do
      let c = String.unsafe_get payload !i in
      if c = '"' then (
        let start = !i + 1 in
        incr i;
        while !i < n && String.unsafe_get payload !i <> '"' do
          if String.unsafe_get payload !i = '\\' && !i + 1 < n then i := !i + 2 else incr i
        done;
        let str_end = !i in
        if !i < n then incr i;
        skip_ws ();
        if not (!i < n && String.unsafe_get payload !i = ':') && str_end > start then
          emit_alnum_tokens ~emit payload start (str_end - start))
      else if is_alnum c then (
        let start = !i in
        while !i < n && is_alnum (String.unsafe_get payload !i) do incr i done;
        let len = !i - start in
        if len >= 2 && not (len = 4 && String.sub payload start 4 = "null") then
          emit_alnum_tokens ~emit payload start len)
      else incr i
    done

let row_sem_tokens (r : Reconstruct.rel_row) =
  let seen = Hashtbl.create 16 and out = ref [] in
  let emit tok = if not (Hashtbl.mem seen tok) then (Hashtbl.replace seen tok (); out := tok :: !out) in
  emit_alnum_tokens ~emit r.key 0 (String.length r.key);
  emit_json_value_tokens ~emit r.payload;
  !out

let create (rows : Reconstruct.rel_row array) : t =
  let n = Array.length rows in
  let sem_counts = Array.make n 0 in
  let sem_all_acc : (string, int list) Hashtbl.t = Hashtbl.create (max 64 (min 16384 n)) in
  let sem_type_acc : (string, (string, int list) Hashtbl.t) Hashtbl.t = Hashtbl.create 16 in
  let kw_acc : (string, int list) Hashtbl.t = Hashtbl.create (max 64 (min 16384 n)) in
  let push tbl tok rid =
    match Hashtbl.find_opt tbl tok with
    | Some (prev :: _) when prev = rid -> ()
    | Some xs -> Hashtbl.replace tbl tok (rid :: xs)
    | None -> Hashtbl.replace tbl tok [ rid ]
  in
  let type_tbl et =
    match Hashtbl.find_opt sem_type_acc et with
    | Some tbl -> tbl
    | None -> let tbl = Hashtbl.create 64 in Hashtbl.replace sem_type_acc et tbl; tbl
  in
  let seen_sem = Hashtbl.create 32 and seen_kw = Hashtbl.create 32 in
  for rid = 0 to n - 1 do
    let r = Array.unsafe_get rows rid in
    let t_acc = type_tbl r.entity_type in
    Hashtbl.clear seen_sem;
    Hashtbl.clear seen_kw;
    let cnt = ref 0 in
    let emit_sem tok =
      if not (Hashtbl.mem seen_sem tok) then (
        Hashtbl.replace seen_sem tok ();
        incr cnt;
        push sem_all_acc tok rid;
        push t_acc tok rid);
      if not (Hashtbl.mem seen_kw tok) then (
        Hashtbl.replace seen_kw tok ();
        push kw_acc tok rid)
    in
    let emit_kw tok =
      if not (Hashtbl.mem seen_kw tok) then (
        Hashtbl.replace seen_kw tok ();
        push kw_acc tok rid)
    in
    emit_alnum_tokens ~emit:emit_sem r.key 0 (String.length r.key);
    emit_json_value_tokens ~emit:emit_sem r.payload;
    sem_counts.(rid) <- !cnt;
    emit_alnum_tokens ~emit:emit_kw r.entity_type 0 (String.length r.entity_type);
    emit_alnum_tokens ~emit:emit_kw r.author 0 (String.length r.author);
    emit_alnum_tokens ~emit:emit_kw r.schema 0 (String.length r.schema);
    emit_alnum_tokens ~emit:emit_kw r.payload 0 (String.length r.payload)
  done;
  let freeze tbl =
    let out = Hashtbl.create (Hashtbl.length tbl) in
    Hashtbl.iter
      (fun k rev_ids ->
        let len = List.length rev_ids in
        let arr = Array.make len 0 in
        let rec fill i = function [] -> () | x :: tl -> arr.(i) <- x; fill (i - 1) tl in
        fill (len - 1) rev_ids;
        Hashtbl.replace out k arr)
      tbl;
    out
  in
  let sem_by_type = Hashtbl.create (Hashtbl.length sem_type_acc) in
  Hashtbl.iter (fun et acc -> Hashtbl.replace sem_by_type et (freeze acc)) sem_type_acc;
  let kw_postings = freeze kw_acc in
  let all_l = ref [] and alpha_l = ref [] in
  Hashtbl.iter (fun k _ -> all_l := k :: !all_l; if has_alpha k then alpha_l := k :: !alpha_l) kw_postings;
  { rows; sem_counts; sem_all = freeze sem_all_acc; sem_by_type; kw_postings;
    alpha_keys = Array.of_list !alpha_l; all_keys = Array.of_list !all_l }

let bsearch_mem (arr : int array) (x : int) =
  let rec loop lo hi =
    if lo >= hi then false
    else let mid = lo + ((hi - lo) lsr 1) in let v = Array.unsafe_get arr mid in
         if v = x then true else if v < x then loop (mid + 1) hi else loop lo mid
  in
  loop 0 (Array.length arr)

let contains_sub hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true else if nl > hl then false
  else
    let n0 = String.unsafe_get needle 0 and last = hl - nl in
    let rec m i j = j = nl || (String.unsafe_get hay (i + j) = String.unsafe_get needle j && m i (j + 1)) in
    let rec loop i = i <= last && ((String.unsafe_get hay i = n0 && m i 1) || loop (i + 1)) in
    loop 0

let merge_sorted_arrays = function
  | [] -> [||]
  | [ a ] -> a
  | arrs ->
      let seen = Int_tbl.create 64 in
      List.iter (Array.iter (fun x -> Int_tbl.replace seen x ())) arrs;
      let res = Array.of_list (Int_tbl.fold (fun x () acc -> x :: acc) seen []) in
      Array.sort Int.compare res;
      res

let intersect_sorted (a : int array) (b : int array) : int array =
  let na = Array.length a and nb = Array.length b in
  if na = 0 || nb = 0 then [||]
  else if na * 8 < nb then
    let acc = ref [] in
    for i = 0 to na - 1 do let x = Array.unsafe_get a i in if bsearch_mem b x then acc := x :: !acc done;
    Array.of_list (List.rev !acc)
  else
    let i = ref 0 and j = ref 0 and acc = ref [] in
    while !i < na && !j < nb do
      let va = Array.unsafe_get a !i and vb = Array.unsafe_get b !j in
      if va = vb then (acc := va :: !acc; incr i; incr j) else if va < vb then incr i else incr j
    done;
    Array.of_list (List.rev !acc)

let keyword_candidates t ~tokens =
  let n = Array.length t.rows in
  if n = 0 then Some [||]
  else
    let sub_toks = ref [] in
    List.iter (fun q -> emit_alnum_tokens ~emit:(fun s -> sub_toks := s :: !sub_toks) q 0 (String.length q)) tokens;
    match !sub_toks with
    | [] -> None
    | subs ->
        let lists =
          List.filter_map
            (fun sub ->
              let keys = if has_alpha sub then t.alpha_keys else t.all_keys in
              if Array.length keys > 32768 then None
              else
                let matched_arrs = ref [] and total = ref 0 in
                for k = 0 to Array.length keys - 1 do
                  let key = Array.unsafe_get keys k in
                  if contains_sub key sub then
                    match Hashtbl.find_opt t.kw_postings key with
                    | Some arr -> matched_arrs := arr :: !matched_arrs; total := !total + Array.length arr
                    | None -> ()
                done;
                if !total > n / 4 then None else Some (!total, !matched_arrs))
            subs
          |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
        in
        match lists with
        | [] -> None
        | (_, first_arrs) :: rest ->
            let cur = ref (merge_sorted_arrays first_arrs) in
            List.iter (fun (_, arrs) -> if Array.length !cur > 0 then cur := intersect_sorted !cur (merge_sorted_arrays arrs)) rest;
            Some !cur

let semantic_candidates ?entity_type ?allowed_ids ~criterion ~(source : Reconstruct.rel_row) ~threshold ~limit t =
  if limit <= 0 || Array.length t.rows = 0 then []
  else
    let ltoks = row_sem_tokens source in
    let sa = List.length ltoks in
    let postings_opt =
      match entity_type with
      | None -> Some t.sem_all
      | Some et -> Hashtbl.find_opt t.sem_by_type et
    in
    match (sa, postings_opt) with
    | 0, _ | _, None -> []
    | _, Some postings ->
        let c_tbl = Hashtbl.create 16 in
        emit_alnum_tokens ~emit:(fun tok -> Hashtbl.replace c_tbl tok ()) criterion 0 (String.length criterion);
        let sc = Hashtbl.length c_tbl in
        let with_posts =
          List.filter_map
            (fun tok ->
              match Hashtbl.find_opt postings tok with
              | Some arr when Array.length arr > 0 -> Some (arr, Hashtbl.mem c_tbl tok)
              | _ -> None)
            ltoks
          |> List.sort (fun (a, _) (b, _) -> Int.compare (Array.length a) (Array.length b))
        in
        let m = List.length with_posts in
        let l_in_c = List.fold_left (fun acc (_, in_c) -> if in_c then acc + 1 else acc) 0 with_posts in
        let max_boost = if sc = 0 then 0.0 else 0.15 *. (float_of_int l_in_c /. float_of_int sc) in
        let j_min = max 0.0 (threshold -. max_boost) in
        let min_hits = max 1 (int_of_float (ceil (j_min *. float_of_int sa))) in
        if m < min_hits then []
        else
          let prefix_len = m - min_hits + 1 in
          let rec split_at k acc = function
            | rest when k <= 0 -> (List.rev acc, rest)
            | [] -> (List.rev acc, [])
            | x :: tl -> split_at (k - 1) (x :: acc) tl
          in
          let prefix_posts, suffix_posts = split_at prefix_len [] with_posts in
          let counts = Int_tbl.create 64 in
          List.iter
            (fun (arr, in_c) ->
              let delta = (1 lsl 16) lor (if in_c then 1 else 0) in
              for i = 0 to Array.length arr - 1 do
                let rid = Array.unsafe_get arr i in
                let ok_id = match allowed_ids with None -> true | Some tbl -> Hashtbl.mem tbl rid in
                if ok_id then
                  let r = Array.unsafe_get t.rows rid in
                  if not (String.equal r.entity_type source.entity_type && String.equal r.key source.key) then
                    let prev = match Int_tbl.find counts rid with exception Not_found -> 0 | v -> v in
                    Int_tbl.replace counts rid (prev + delta)
              done)
            prefix_posts;
          let cand_ids =
            Int_tbl.fold (fun rid packed acc -> (rid, packed) :: acc) counts []
            |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
          in
          let rec collect acc n = function
            | [] -> List.rev acc
            | _ when n <= 0 -> List.rev acc
            | (rid, packed) :: rest ->
                let hits = ref (packed lsr 16) and both_c = ref (packed land 0xFFFF) in
                List.iter (fun (arr, in_c) -> if bsearch_mem arr rid then (incr hits; if in_c then incr both_c)) suffix_posts;
                if !hits < min_hits then collect acc n rest
                else
                  let sb = Array.unsafe_get t.sem_counts rid in
                  let union = sa + sb - !hits in
                  let base = if union <= 0 then 0.0 else float_of_int !hits /. float_of_int union in
                  let score =
                    if base <= 0.0 then 0.0
                    else min 1.0 (base +. (if sc = 0 then 0.0 else 0.15 *. (float_of_int !both_c /. float_of_int sc)))
                  in
                  if score >= threshold then collect ((Array.unsafe_get t.rows rid, score) :: acc) (n - 1) rest
                  else collect acc n rest
          in
          collect [] limit cand_ids
