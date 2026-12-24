(* Pure ASCII tokenization, posting compaction, and zero-AST JSON field extraction. *)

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
  ignore buf;
  let last = start + len - 1 in
  let i = ref start in
  while !i <= last do
    if is_ch (String.unsafe_get s !i) then (
      let st = !i and has_upper = ref false in
      while !i <= last && is_ch (String.unsafe_get s !i) do
        let c = String.unsafe_get s !i in
        if c >= 'A' && c <= 'Z' then has_upper := true;
        incr i
      done;
      let tlen = !i - st in
      if tlen >= min_len then
        if not !has_upper then emit (String.sub s st tlen)
        else
          let b = Bytes.create tlen in
          for k = 0 to tlen - 1 do Bytes.unsafe_set b k (ascii_lower (String.unsafe_get s (st + k))) done;
          emit (Bytes.unsafe_to_string b))
    else incr i
  done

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
        if not (!i < n && String.unsafe_get payload !i = ':') && str_end > start then
          emit_alnum ~buf ~emit payload start (str_end - start))
      else if is_alnum c then (
        let start = !i in while !i < n && is_alnum (String.unsafe_get payload !i) do incr i done;
        let len = !i - start in
        if len >= 2 && not (len = 4 && String.sub payload start 4 = "null") then emit_alnum ~buf ~emit payload start len)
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
  match Hashtbl.find_opt tbl k with
  | Some (prev :: _) when prev = rid -> ()
  | Some xs -> Hashtbl.replace tbl k (rid :: xs)
  | None -> Hashtbl.replace tbl k [ rid ]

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
              while !i < n && String.unsafe_get p !i <> '"' do
                if String.unsafe_get p !i = '\\' && !i + 1 < n then (has_esc := true; i := !i + 2) else incr i
              done;
              let ve = !i in if !i < n then incr i;
              let v = if not !has_esc then String.sub p vs (ve - vs)
                      else Option.value (List.assoc_opt field (Secondary_index.extract_payload_fields p)) ~default:"" in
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
  else let n0 = String.unsafe_get needle 0 and last = hl - nl in
       let rec m i j = j = nl || (String.unsafe_get hay (i + j) = String.unsafe_get needle j && m i (j + 1)) in
       let rec loop i = i <= last && ((String.unsafe_get hay i = n0 && m i 1) || loop (i + 1)) in loop 0

let contains_ci ~hay ~needle =
  let hlen = String.length hay and nlen = String.length needle in
  if nlen = 0 then true else if nlen > hlen then false
  else let n0 = String.unsafe_get needle 0 and last = hlen - nlen in
       let rec m i j = j = nlen || (ascii_lower (String.unsafe_get hay (i + j)) = String.unsafe_get needle j && m i (j + 1)) in
       let rec loop i = i <= last && ((ascii_lower (String.unsafe_get hay i) = n0 && m i 1) || loop (i + 1)) in loop 0

let query_tokens q =
  String.lowercase_ascii q |> String.split_on_char ' ' |> List.filter_map (fun s -> let tr = String.trim s in if tr = "" then None else Some tr)

let row_matches_field ~field ~value (r : Reconstruct.rel_row) =
  match field with
  | "entity_type" -> r.entity_type = value | "key" -> r.key = value | "author" -> r.author = value | "schema" -> r.schema = value
  | "kind" -> (match r.kind with Frame.Live -> value = "live" | Frame.Tombstone -> value = "tombstone" | Frame.Retract _ -> value = "retract" | Frame.Omitted _ -> value = "omitted")
  | _ ->
      let flc = String.lowercase_ascii field and vlc = String.lowercase_ascii value in
      contains_ci ~hay:r.payload ~needle:flc && contains_ci ~hay:r.payload ~needle:vlc
      && List.exists (fun (k, v) -> k = field && v = value) (Secondary_index.extract_payload_fields r.payload)

let row_matches_tokens tokens (r : Reconstruct.rel_row) =
  match tokens with [] -> true
  | _ -> List.for_all (fun needle -> contains_ci ~hay:r.payload ~needle || contains_ci ~hay:r.key ~needle || contains_ci ~hay:r.entity_type ~needle || contains_ci ~hay:r.author ~needle || contains_ci ~hay:r.schema ~needle) tokens
