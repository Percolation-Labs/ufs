(* Parallel multi-domain inverted token index + copy-on-write delta overlay
   for sub-millisecond reads & fast cold index rebuilds. *)

open Walk_tokens

module Int_tbl = Hashtbl.Make (struct
  type t = int
  let equal = Int.equal
  let hash (x : int) = (x lxor (x lsr 16)) land max_int
end)

type core = {
  rows : Reconstruct.rel_row array;
  sem_counts : int array;
  sem_by_type : (string, (string, int array) Hashtbl.t) Hashtbl.t;
  kw_postings : (string, int array) Hashtbl.t;
  alpha_keys : string array;
  key_alpha_postings : (string, int array) Hashtbl.t;
  key_alpha_keys : string array;
}

type t = {
  base : core;
  superseded : unit Int_tbl.t option;
  extra : core option;
}

let extract_field_index = Walk_tokens.extract_field_index

module Str_tbl = Hashtbl.Make (struct
  type t = string
  let equal = String.equal
  let hash = Hashtbl.hash
end)

let push_rev_str tbl k rid =
  match Str_tbl.find_opt tbl k with
  | Some (prev :: _) when prev = rid -> false
  | Some xs -> Str_tbl.replace tbl k (rid :: xs); true
  | None -> Str_tbl.replace tbl k [ rid ]; true

let freeze_postings_str tbl =
  let out = Hashtbl.create (Str_tbl.length tbl) in
  Str_tbl.iter (fun k rev_ids ->
      let len = List.length rev_ids in let arr = Array.make len 0 in
      let rec fill i = function [] -> () | x :: tl -> Array.unsafe_set arr i x; fill (i - 1) tl in
      fill (len - 1) rev_ids; Hashtbl.replace out k arr) tbl;
  out

(* Index disjoint slice [lo, hi) with zero shared state — safe for OCaml 5 Domains. *)
let build_slice (rows : Reconstruct.rel_row array) lo hi =
  let sem_counts = Array.make (hi - lo) 0 in
  let sem_type_acc : (string, int list Str_tbl.t) Hashtbl.t = Hashtbl.create 16 in
  let kw_acc : int list Str_tbl.t = Str_tbl.create 1024 in
  let ka_acc : int list Str_tbl.t = Str_tbl.create 128 in
  let type_tbl et =
    match Hashtbl.find_opt sem_type_acc et with
    | Some tbl -> tbl
    | None -> let tbl = Str_tbl.create 256 in Hashtbl.replace sem_type_acc et tbl; tbl
  in
  let buf = Buffer.create 0 in
  for rid = lo to hi - 1 do
    let r = Array.unsafe_get rows rid in
    let t_acc = type_tbl r.entity_type and cnt = ref 0 in
    let emit_sem tok = if push_rev_str t_acc tok rid then incr cnt in
    let emit_kw tok = ignore (push_rev_str kw_acc tok rid) in
    emit_alnum ~buf ~emit:emit_sem r.key 0 (String.length r.key);
    emit_json_value_tokens ~buf ~emit:emit_sem r.payload;
    Array.unsafe_set sem_counts (rid - lo) !cnt;
    emit_alpha ~buf ~emit:(fun tok -> ignore (push_rev_str ka_acc tok rid)) r.key 0 (String.length r.key);
    emit_kw_toks ~buf ~emit:emit_kw r.entity_type 0 (String.length r.entity_type);
    emit_kw_toks ~buf ~emit:emit_kw r.author 0 (String.length r.author);
    emit_kw_toks ~buf ~emit:emit_kw r.schema 0 (String.length r.schema);
    emit_kw_toks ~buf ~emit:emit_kw r.payload 0 (String.length r.payload)
  done;
  let sem_by_type = Hashtbl.create (Hashtbl.length sem_type_acc) in
  Hashtbl.iter (fun et acc -> Hashtbl.replace sem_by_type et (freeze_postings_str acc)) sem_type_acc;
  (lo, sem_counts, sem_by_type, freeze_postings_str kw_acc, freeze_postings_str ka_acc)

let merge_posting_tables (tbls : (string, int array) Hashtbl.t list) =
  match tbls with
  | [ single ] -> single
  | _ ->
      let grouped : (string, int array list) Hashtbl.t = Hashtbl.create 1024 in
      List.iter (Hashtbl.iter (fun k arr ->
          let prev = match Hashtbl.find_opt grouped k with Some xs -> xs | None -> [] in
          Hashtbl.replace grouped k (arr :: prev))) tbls;
      let out = Hashtbl.create (Hashtbl.length grouped) in
      Hashtbl.iter (fun k rev_arrs ->
          Hashtbl.replace out k (match rev_arrs with [ a ] -> a | _ -> Array.concat (List.rev rev_arrs))) grouped;
      out

let build_core ?(domains = 8) (rows : Reconstruct.rel_row array) : core =
  let n = Array.length rows in
  let n_dom = if n < 32_768 then 1 else max 1 (min domains (Domain.recommended_domain_count ())) in
  let slices =
    if n_dom = 1 then [ build_slice rows 0 n ]
    else
      let step = (n + n_dom - 1) / n_dom in
      let ranges =
        List.init n_dom (fun d -> let lo = min n (d * step) in (lo, min n (lo + step)))
        |> List.filter (fun (lo, hi) -> lo < hi)
      in
      match ranges with
      | [] -> []
      | (lo0, hi0) :: rest ->
          let handles = List.map (fun (lo, hi) -> Domain.spawn (fun () -> build_slice rows lo hi)) rest in
          let first = build_slice rows lo0 hi0 in
          first :: List.map Domain.join handles
  in
  let sem_counts = Array.make n 0 in
  List.iter (fun (lo, sc, _, _, _) -> Array.blit sc 0 sem_counts lo (Array.length sc)) slices;
  let all_types = Hashtbl.create 16 in
  List.iter (fun (_, _, sbt, _, _) -> Hashtbl.iter (fun et t ->
      let prev = match Hashtbl.find_opt all_types et with Some xs -> xs | None -> [] in
      Hashtbl.replace all_types et (t :: prev)) sbt) slices;
  let sem_by_type = Hashtbl.create (Hashtbl.length all_types) in
  Hashtbl.iter (fun et rev_ts -> Hashtbl.replace sem_by_type et (merge_posting_tables (List.rev rev_ts))) all_types;
  let kw_postings = merge_posting_tables (List.map (fun (_, _, _, kw, _) -> kw) slices) in
  let key_alpha_postings = merge_posting_tables (List.map (fun (_, _, _, _, ka) -> ka) slices) in
  let alpha_l = Hashtbl.fold (fun k _ acc -> if has_alpha k then k :: acc else acc) kw_postings [] in
  let ka_keys = Array.of_list (Hashtbl.fold (fun k _ acc -> k :: acc) key_alpha_postings []) in
  { rows; sem_counts; sem_by_type; kw_postings; alpha_keys = Array.of_list alpha_l; key_alpha_postings; key_alpha_keys = ka_keys }

let create ?(domains = 8) (rows : Reconstruct.rel_row array) : t =
  { base = build_core ~domains rows; superseded = None; extra = None }

let with_overlay t ~superseded ~extra_rows =
  let sup = Int_tbl.create (max 16 (List.length superseded)) in
  List.iter (fun rid -> Int_tbl.replace sup rid ()) superseded;
  let extra =
    if Array.length extra_rows = 0 then None
    else (
      let sorted = Array.copy extra_rows in
      Array.sort (fun (a : Reconstruct.rel_row) b ->
          match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c) sorted;
      Some (build_core ~domains:1 sorted))
  in
  { base = t.base; superseded = Some sup; extra }

let overlay_size t = match t.extra with None -> 0 | Some e -> Array.length e.rows

let merge_sorted_arrays = function
  | [] -> [||] | [ a ] -> a
  | arrs ->
      let seen = Int_tbl.create 64 in
      List.iter (Array.iter (fun x -> Int_tbl.replace seen x ())) arrs;
      let res = Array.of_list (Int_tbl.fold (fun x () acc -> x :: acc) seen []) in
      Array.sort Int.compare res; res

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
    done; Array.of_list (List.rev !acc)

let kw_cands_core (c : core) ~tokens =
  let n = Array.length c.rows in
  if n = 0 then Some [||]
  else
    let sub_toks = ref [] and buf = Buffer.create 32 in
    List.iter (fun q -> emit_kw_toks ~buf ~emit:(fun s -> sub_toks := s :: !sub_toks) q 0 (String.length q)) tokens;
    match !sub_toks with
    | [] -> None
    | subs ->
        let scan_keys keys postings needle matched_arrs total =
          for k = 0 to Array.length keys - 1 do
            let key = Array.unsafe_get keys k in
            if contains_sub key needle then
              match Hashtbl.find_opt postings key with
              | Some arr -> matched_arrs := arr :: !matched_arrs; total := !total + Array.length arr
              | None -> ()
          done
        in
        let lists =
          List.filter_map (fun sub ->
              let arun = longest_alpha_run sub in
              if arun = "" || Array.length c.alpha_keys > 32768 || Array.length c.key_alpha_keys > 32768 then None
              else let m = ref [] and tot = ref 0 in
                   scan_keys c.alpha_keys c.kw_postings sub m tot;
                   scan_keys c.key_alpha_keys c.key_alpha_postings arun m tot;
                   if !tot > n / 4 then None else Some (!tot, !m)) subs
          |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
        in
        match lists with
        | [] -> None
        | (_, first_arrs) :: rest ->
            let cur = ref (merge_sorted_arrays first_arrs) in
            List.iter (fun (_, arrs) -> if Array.length !cur > 0 then cur := intersect_sorted !cur (merge_sorted_arrays arrs)) rest;
            Some !cur

let keyword_candidates t ~tokens =
  match kw_cands_core t.base ~tokens with
  | None -> None
  | Some base_ids ->
      let filtered = match t.superseded with
        | None -> base_ids
        | Some sup -> Array.of_list (Array.to_list base_ids |> List.filter (fun id -> not (Int_tbl.mem sup id)))
      in
      let extra_rows = match t.extra with None -> [||] | Some ex -> ex.rows in
      Some (filtered, extra_rows)

let sem_in_postings (c : core) ?superseded ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~(source : Reconstruct.rel_row) ~threshold ~limit postings =
  let with_posts =
    List.filter_map (fun tok -> match Hashtbl.find_opt postings tok with Some arr when Array.length arr > 0 -> Some (arr, Hashtbl.mem c_tbl tok) | _ -> None) ltoks
    |> List.sort (fun (a, _) (b, _) -> Int.compare (Array.length a) (Array.length b))
  in
  let m = List.length with_posts in
  let l_in_c = List.fold_left (fun acc (_, in_c) -> if in_c then acc + 1 else acc) 0 with_posts in
  let j_min = max 0.0 (threshold -. (if sc = 0 then 0.0 else 0.15 *. (float_of_int l_in_c /. float_of_int sc))) in
  let min_hits = max 1 (int_of_float (ceil (j_min *. float_of_int sa))) in
  if m < min_hits then []
  else
    let rec split_at k acc = function rest when k <= 0 -> (List.rev acc, rest) | [] -> (List.rev acc, []) | x :: tl -> split_at (k - 1) (x :: acc) tl in
    let prefix_posts, suffix_posts = split_at (m - min_hits + 1) [] with_posts in
    let counts = Int_tbl.create 64 in
    List.iter (fun (arr, in_c) ->
        let delta = (1 lsl 16) lor (if in_c then 1 else 0) in
        for i = 0 to Array.length arr - 1 do
          let rid = Array.unsafe_get arr i in
          let ok_sup = match superseded with None -> true | Some sup -> not (Int_tbl.mem sup rid) in
          if ok_sup && (match allowed_ids with None -> true | Some tbl -> Hashtbl.mem tbl rid) then
            let r = Array.unsafe_get c.rows rid in
            if not (String.equal r.entity_type source.entity_type && String.equal r.key source.key) then
              let prev = match Int_tbl.find counts rid with exception Not_found -> 0 | v -> v in
              Int_tbl.replace counts rid (prev + delta)
        done) prefix_posts;
    let cand_ids = Int_tbl.fold (fun rid packed acc -> (rid, packed) :: acc) counts [] |> List.sort (fun (a, _) (b, _) -> Int.compare a b) in
    let rec collect acc n = function
      | [] -> List.rev acc | _ when n <= 0 -> List.rev acc
      | (rid, packed) :: rest ->
          let hits = ref (packed lsr 16) and both_c = ref (packed land 0xFFFF) in
          List.iter (fun (arr, in_c) -> if bsearch_mem arr rid then (incr hits; if in_c then incr both_c)) suffix_posts;
          if !hits < min_hits then collect acc n rest
          else
            let sb = Array.unsafe_get c.sem_counts rid in
            let union = sa + sb - !hits in
            let base = if union <= 0 then 0.0 else float_of_int !hits /. float_of_int union in
            let score = if base <= 0.0 then 0.0 else min 1.0 (base +. (if sc = 0 then 0.0 else 0.15 *. (float_of_int !both_c /. float_of_int sc))) in
            if score >= threshold then collect ((Array.unsafe_get c.rows rid, score) :: acc) (n - 1) rest else collect acc n rest
    in
    collect [] limit cand_ids

let sem_on_core ?entity_type ?superseded ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit (c : core) =
  match entity_type with
  | Some et -> (match Hashtbl.find_opt c.sem_by_type et with None -> [] | Some p -> sem_in_postings c ?superseded ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit p)
  | None -> Hashtbl.fold (fun _ p acc -> sem_in_postings c ?superseded ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit p @ acc) c.sem_by_type []

let semantic_candidates ?entity_type ?allowed_ids ~criterion ~(source : Reconstruct.rel_row) ~threshold ~limit t =
  if limit <= 0 || Array.length t.base.rows = 0 then []
  else
    let ltoks = row_sem_tokens source in
    let sa = List.length ltoks in
    if sa = 0 then []
    else
      let c_tbl = Hashtbl.create 16 and buf = Buffer.create 24 in
      emit_alnum ~buf ~emit:(fun tok -> Hashtbl.replace c_tbl tok ()) criterion 0 (String.length criterion);
      let sc = Hashtbl.length c_tbl in
      let base_hits = sem_on_core ?entity_type ?superseded:t.superseded ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit t.base in
      let extra_hits = match t.extra with None -> [] | Some ex -> sem_on_core ?entity_type ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit ex in
      let merged =
        if extra_hits = [] then base_hits
        else List.sort (fun ((a : Reconstruct.rel_row), _) (b, _) -> compare (a.entity_type, a.key) (b.entity_type, b.key)) (base_hits @ extra_hits)
      in
      let rec take n acc = function [] -> List.rev acc | _ when n <= 0 -> List.rev acc | x :: tl -> take (n - 1) (x :: acc) tl in
      take limit [] merged
