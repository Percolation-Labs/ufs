(* Lazy immutable inverted token index + zero-AST streaming field indexer for
   sub-millisecond bitemporal keyword, field, and semantic candidate reads. *)

module Int_tbl = Hashtbl.Make (struct
  type t = int
  let equal = Int.equal
  let hash (x : int) = (x lxor (x lsr 16)) land max_int
end)

type t = {
  rows : Reconstruct.rel_row array;
  sem_counts : int array;
  sem_by_type : (string, (string, int array) Hashtbl.t) Hashtbl.t;
  kw_postings : (string, int array) Hashtbl.t;
  alpha_keys : string array;
  key_alpha_postings : (string, int array) Hashtbl.t;
  key_alpha_keys : string array;
}

let ascii_lower c = if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_alnum c = is_alpha c || (c >= '0' && c <= '9')
let is_kw_char c = is_alnum c || c = '-' || c = '_'

let has_alpha s =
  let n = String.length s in
  let rec loop i = i < n && (let c = String.unsafe_get s i in (c >= 'a' && c <= 'z') || loop (i + 1)) in
  loop 0

let longest_alpha_run s =
  let n = String.length s and best_s = ref 0 and best_l = ref 0 and i = ref 0 in
  while !i < n do
    if is_alpha (String.unsafe_get s !i) then (
      let st = !i in
      while !i < n && is_alpha (String.unsafe_get s !i) do incr i done;
      let len = !i - st in
      if len > !best_l then (best_s := st; best_l := len))
    else incr i
  done;
  if !best_l = 0 then "" else String.sub s !best_s !best_l

let emit_tokens ~min_len ~is_ch ~buf ~emit s start len =
  Buffer.clear buf;
  let flush () = if Buffer.length buf >= min_len then emit (Buffer.contents buf); Buffer.clear buf in
  for i = start to start + len - 1 do
    let c = String.unsafe_get s i in
    if is_ch c then Buffer.add_char buf (ascii_lower c) else flush ()
  done;
  flush ()

let emit_alnum ~buf ~emit s start len = emit_tokens ~min_len:2 ~is_ch:is_alnum ~buf ~emit s start len
let emit_kw_toks ~buf ~emit s start len = emit_tokens ~min_len:2 ~is_ch:is_kw_char ~buf ~emit s start len
let emit_alpha ~buf ~emit s start len = emit_tokens ~min_len:1 ~is_ch:is_alpha ~buf ~emit s start len

let emit_json_value_tokens ~buf ~emit payload =
  let n = String.length payload and i = ref 0 in
  let skip_ws () = while !i < n && (let c = String.unsafe_get payload !i in c = ' ' || c = '\t' || c = '\n' || c = '\r') do incr i done in
  skip_ws ();
  if !i >= n || (let c = String.unsafe_get payload !i in c <> '{' && c <> '[') then emit_alnum ~buf ~emit payload 0 n
  else
    while !i < n do
      let c = String.unsafe_get payload !i in
      if c = '"' then (
        let start = !i + 1 in incr i;
        while !i < n && String.unsafe_get payload !i <> '"' do
          if String.unsafe_get payload !i = '\\' && !i + 1 < n then i := !i + 2 else incr i
        done;
        let str_end = !i in if !i < n then incr i;
        skip_ws ();
        if not (!i < n && String.unsafe_get payload !i = ':') && str_end > start then emit_alnum ~buf ~emit payload start (str_end - start))
      else if is_alnum c then (
        let start = !i in while !i < n && is_alnum (String.unsafe_get payload !i) do incr i done;
        let len = !i - start in if len >= 2 && not (len = 4 && String.sub payload start 4 = "null") then emit_alnum ~buf ~emit payload start len)
      else incr i
    done

let freeze_postings tbl =
  let out = Hashtbl.create (Hashtbl.length tbl) in
  Hashtbl.iter (fun k rev_ids ->
      let len = List.length rev_ids in let arr = Array.make len 0 in
      let rec fill i = function [] -> () | x :: tl -> arr.(i) <- x; fill (i - 1) tl in
      fill (len - 1) rev_ids; Hashtbl.replace out k arr) tbl;
  out

let push_rev tbl k rid =
  match Hashtbl.find_opt tbl k with Some (prev :: _) when prev = rid -> () | Some xs -> Hashtbl.replace tbl k (rid :: xs) | None -> Hashtbl.replace tbl k [ rid ]

let extract_field_index (rows : Reconstruct.rel_row array) ~field =
  let flen = String.length field and acc : (string, int list) Hashtbl.t = Hashtbl.create 64 in
  for rid = 0 to Array.length rows - 1 do
    let p = (Array.unsafe_get rows rid).payload in
    let n = String.length p and i = ref 0 and depth = ref 0 in
    let ws () = while !i < n && (let ch = String.unsafe_get p !i in ch = ' ' || ch = '\t' || ch = '\n' || ch = '\r') do incr i done in
    while !i < n do
      let c = String.unsafe_get p !i in
      if c = '{' then (incr depth; incr i) else if c = '}' then (decr depth; incr i)
      else if c = '"' then (
        let ks = !i + 1 in incr i;
        while !i < n && String.unsafe_get p !i <> '"' do if String.unsafe_get p !i = '\\' && !i + 1 < n then i := !i + 2 else incr i done;
        let ke = !i in if !i < n then incr i; ws ();
        if !depth = 1 && !i < n && String.unsafe_get p !i = ':' && ke - ks = flen && String.sub p ks flen = field then (
          incr i; ws ();
          if !i < n then
            if String.unsafe_get p !i = '"' then (
              let vs = !i + 1 and has_esc = ref false in incr i;
              while !i < n && String.unsafe_get p !i <> '"' do if String.unsafe_get p !i = '\\' && !i + 1 < n then (has_esc := true; i := !i + 2) else incr i done;
              let ve = !i in if !i < n then incr i;
              let v = if not !has_esc then String.sub p vs (ve - vs) else Option.value (List.assoc_opt field (Secondary_index.extract_payload_fields p)) ~default:"" in
              if v <> "" || not !has_esc then push_rev acc v rid)
            else (
              let vs = !i in
              while !i < n && (let ch = String.unsafe_get p !i in ch <> ',' && ch <> '}' && ch <> ' ' && ch <> '\n' && ch <> '\r' && ch <> '\t') do incr i done;
              let raw = String.sub p vs (!i - vs) in if raw <> "" && raw <> "null" then push_rev acc raw rid)))
      else incr i
    done
  done;
  freeze_postings acc

let row_sem_tokens (r : Reconstruct.rel_row) =
  let seen = Hashtbl.create 16 and out = ref [] and buf = Buffer.create 32 in
  let emit tok = if not (Hashtbl.mem seen tok) then (Hashtbl.replace seen tok (); out := tok :: !out) in
  emit_alnum ~buf ~emit r.key 0 (String.length r.key);
  emit_json_value_tokens ~buf ~emit r.payload;
  !out

let create (rows : Reconstruct.rel_row array) : t =
  let n = Array.length rows in
  let sem_counts = Array.make n 0 in
  let sem_type_acc : (string, (string, int list) Hashtbl.t) Hashtbl.t = Hashtbl.create 16 in
  let kw_acc : (string, int list) Hashtbl.t = Hashtbl.create 1024 in
  let ka_acc : (string, int list) Hashtbl.t = Hashtbl.create 256 in
  let type_tbl et =
    match Hashtbl.find_opt sem_type_acc et with
    | Some tbl -> tbl | None -> let tbl = Hashtbl.create 64 in Hashtbl.replace sem_type_acc et tbl; tbl
  in
  let seen_sem = Hashtbl.create 32 and seen_kw = Hashtbl.create 32 and buf = Buffer.create 64 in
  for rid = 0 to n - 1 do
    let r = Array.unsafe_get rows rid in
    let t_acc = type_tbl r.entity_type in
    Hashtbl.clear seen_sem; Hashtbl.clear seen_kw;
    let cnt = ref 0 in
    let emit_sem tok = if not (Hashtbl.mem seen_sem tok) then (Hashtbl.replace seen_sem tok (); incr cnt; push_rev t_acc tok rid) in
    let emit_kw tok = if not (Hashtbl.mem seen_kw tok) then (Hashtbl.replace seen_kw tok (); push_rev kw_acc tok rid) in
    emit_alnum ~buf ~emit:emit_sem r.key 0 (String.length r.key);
    emit_json_value_tokens ~buf ~emit:emit_sem r.payload;
    sem_counts.(rid) <- !cnt;
    emit_alpha ~buf ~emit:(fun tok -> push_rev ka_acc tok rid) r.key 0 (String.length r.key);
    emit_kw_toks ~buf ~emit:emit_kw r.entity_type 0 (String.length r.entity_type);
    emit_kw_toks ~buf ~emit:emit_kw r.author 0 (String.length r.author);
    emit_kw_toks ~buf ~emit:emit_kw r.schema 0 (String.length r.schema);
    emit_kw_toks ~buf ~emit:emit_kw r.payload 0 (String.length r.payload)
  done;
  let sem_by_type = Hashtbl.create (Hashtbl.length sem_type_acc) in
  Hashtbl.iter (fun et acc -> Hashtbl.replace sem_by_type et (freeze_postings acc)) sem_type_acc;
  let kw_postings = freeze_postings kw_acc and key_alpha_postings = freeze_postings ka_acc in
  let alpha_l = Hashtbl.fold (fun k _ acc -> if has_alpha k then k :: acc else acc) kw_postings [] in
  let ka_keys = Array.of_list (Hashtbl.fold (fun k _ acc -> k :: acc) key_alpha_postings []) in
  { rows; sem_counts; sem_by_type; kw_postings; alpha_keys = Array.of_list alpha_l;
    key_alpha_postings; key_alpha_keys = ka_keys }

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
    done;
    Array.of_list (List.rev !acc)

let keyword_candidates t ~tokens =
  let n = Array.length t.rows in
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
              | Some arr -> matched_arrs := arr :: !matched_arrs; total := !total + Array.length arr | None -> ()
          done
        in
        let lists =
          List.filter_map (fun sub ->
              let arun = longest_alpha_run sub in
              if arun = "" || Array.length t.alpha_keys > 32768 || Array.length t.key_alpha_keys > 32768 then None
              else
                let matched_arrs = ref [] and total = ref 0 in
                scan_keys t.alpha_keys t.kw_postings sub matched_arrs total;
                scan_keys t.key_alpha_keys t.key_alpha_postings arun matched_arrs total;
                if !total > n / 4 then None else Some (!total, !matched_arrs)) subs
          |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
        in
        match lists with
        | [] -> None
        | (_, first_arrs) :: rest ->
            let cur = ref (merge_sorted_arrays first_arrs) in
            List.iter (fun (_, arrs) -> if Array.length !cur > 0 then cur := intersect_sorted !cur (merge_sorted_arrays arrs)) rest;
            Some !cur

let sem_in_postings t ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~(source : Reconstruct.rel_row) ~threshold ~limit postings =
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
          if (match allowed_ids with None -> true | Some tbl -> Hashtbl.mem tbl rid) then
            let r = Array.unsafe_get t.rows rid in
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
            let sb = Array.unsafe_get t.sem_counts rid in
            let union = sa + sb - !hits in
            let base = if union <= 0 then 0.0 else float_of_int !hits /. float_of_int union in
            let score = if base <= 0.0 then 0.0 else min 1.0 (base +. (if sc = 0 then 0.0 else 0.15 *. (float_of_int !both_c /. float_of_int sc))) in
            if score >= threshold then collect ((rid, score) :: acc) (n - 1) rest else collect acc n rest
    in
    collect [] limit cand_ids

let semantic_candidates ?entity_type ?allowed_ids ~criterion ~(source : Reconstruct.rel_row) ~threshold ~limit t =
  if limit <= 0 || Array.length t.rows = 0 then []
  else
    let ltoks = row_sem_tokens source in
    let sa = List.length ltoks in
    if sa = 0 then []
    else
      let c_tbl = Hashtbl.create 16 and buf = Buffer.create 24 in
      emit_alnum ~buf ~emit:(fun tok -> Hashtbl.replace c_tbl tok ()) criterion 0 (String.length criterion);
      let sc = Hashtbl.length c_tbl in
      match entity_type with
      | Some et -> (
          match Hashtbl.find_opt t.sem_by_type et with
          | None -> []
          | Some postings ->
              sem_in_postings t ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit postings
              |> List.map (fun (rid, s) -> (Array.unsafe_get t.rows rid, s)))
      | None ->
          let all_hits =
            Hashtbl.fold (fun _ postings acc -> sem_in_postings t ?allowed_ids ~c_tbl ~sc ~ltoks ~sa ~source ~threshold ~limit postings @ acc) t.sem_by_type []
            |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
          in
          let rec take n acc = function [] -> List.rev acc | _ when n <= 0 -> List.rev acc | (rid, s) :: tl -> take (n - 1) ((Array.unsafe_get t.rows rid, s) :: acc) tl in
          take limit [] all_hits
