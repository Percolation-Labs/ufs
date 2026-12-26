(* Fast stemmed BM25 over live bitemporal Reconstruct.rel_row arrays with
   query-time fuzzy 3-gram expansion only for out-of-vocabulary terms. *)

type t = {
  rows : Reconstruct.rel_row array;
  postings : (string, (int * int) array) Hashtbl.t;
  idf : (string, float) Hashtbl.t;
  vocab : string array;
  dlen : int array;
  avg_dl : float;
}

let normalize_ws s =
  let b = Buffer.create (String.length s) and sp = ref true in
  String.iter
    (function ' ' | '\t' | '\n' | '\r' -> if not !sp then (Buffer.add_char b ' '; sp := true) | c -> Buffer.add_char b c; sp := false)
    s;
  String.trim (Buffer.contents b)

(* UTF-8 safe prefix truncation: never slices inside a multi-byte UTF-8 sequence. *)
let utf8_trunc n s =
  let s = normalize_ws s in
  let len = String.length s in
  if len <= n then s
  else
    let i = ref n in
    while !i > 0 && Char.code s.[!i] land 0xc0 = 0x80 do decr i done;
    String.sub s 0 !i

(* Strip HTML tags, markdown links/fences/formatting noise while preserving prose & flags. *)
let clean_prose s =
  let len = String.length s and b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    if c = '<' then (
      let j = ref (!i + 1) in
      while !j < len && s.[!j] <> '>' && !j - !i < 160 do incr j done;
      if !j < len && s.[!j] = '>' then (Buffer.add_char b ' '; i := !j + 1)
      else (Buffer.add_char b c; incr i))
    else if c = '`' then (Buffer.add_char b ' '; incr i)
    else if c = '*' || c = '~' then incr i
    else if c = '[' then (
      (* Convert [label](url) -> label *)
      let j = ref (!i + 1) in
      while !j < len && s.[!j] <> ']' && !j - !i < 120 do incr j done;
      if !j + 1 < len && s.[!j] = ']' && s.[!j + 1] = '(' then (
        let k = ref (!j + 2) in
        while !k < len && s.[!k] <> ')' && !k - !j < 240 do incr k done;
        if !k < len && s.[!k] = ')' then (
          Buffer.add_substring b s (!i + 1) (!j - !i - 1);
          i := !k + 1)
        else (Buffer.add_char b c; incr i))
      else (Buffer.add_char b c; incr i))
    else (Buffer.add_char b c; incr i)
  done;
  normalize_ws (Buffer.contents b)

let split_long_chunks ~max_c ~overlap body =
  let n = String.length body in
  if n <= max_c then [ body ]
  else
    let rec go acc pos =
      if pos >= n then List.rev acc
      else
        let target = min n (pos + max_c) in
        let cut =
          if target >= n then n
          else
            let i = ref target in
            while !i > pos + (max_c / 2) && body.[!i - 1] <> '\n' && body.[!i - 1] <> ' ' do decr i done;
            let k = ref (if !i > pos + (max_c / 2) then !i else target) in
            while !k > pos && Char.code body.[!k] land 0xc0 = 0x80 do decr k done;
            max (pos + 1) !k
        in
        let piece = String.trim (String.sub body pos (cut - pos)) in
        let acc = if String.length piece >= 30 then piece :: acc else acc in
        if cut >= n then List.rev acc
        else
          let j = ref (max (pos + 1) (cut - overlap)) in
          while !j < n && Char.code body.[!j] land 0xc0 = 0x80 do incr j done;
          go acc !j
    in go [] 0

let split_markdown_chunks ~base_key ~max_c ~overlap raw =
  let sections = ref [] and cur_title = ref base_key and cur_buf = Buffer.create 256 and idx = ref 0 and in_fence = ref false in
  let flush () =
    let body = String.trim (Buffer.contents cur_buf) in
    Buffer.clear cur_buf;
    if String.length (clean_prose body) >= 35 then
      List.iter (fun chunk -> incr idx; sections := (Printf.sprintf "%s#%d" base_key !idx, !cur_title, chunk) :: !sections)
        (split_long_chunks ~max_c ~overlap body)
  in
  List.iter (fun l ->
    let t = String.trim l in
    if String.starts_with ~prefix:"```" t || String.starts_with ~prefix:"~~~" t then (
      in_fence := not !in_fence; Buffer.add_string cur_buf l; Buffer.add_char cur_buf '\n')
    else if (not !in_fence) && String.starts_with ~prefix:"#" t then (
      flush ();
      let h = clean_prose (String.map (function '#' -> ' ' | c -> c) t) in
      cur_title := if h = "" then base_key else base_key ^ " — " ^ h)
    else (Buffer.add_string cur_buf l; Buffer.add_char cur_buf '\n')) (String.split_on_char '\n' raw);
  flush (); List.rev !sections

let is_stop = function
  | "the" | "and" | "for" | "that" | "this" | "with" | "from" | "are" | "was"
  | "were" | "what" | "which" | "who" | "whom" | "when" | "where" | "why"
  | "how" | "does" | "did" | "has" | "have" | "had" | "into" | "about" | "over"
  | "their" | "there" | "been" | "will" | "can" | "not" | "but" | "all" | "any"
  | "its" | "our" | "you" | "your" | "use" | "using" | "instead" | "than" -> true
  | s -> String.length s < 2

let stem w =
  let n = String.length w in
  if n > 5 && String.ends_with ~suffix:"ing" w then String.sub w 0 (n - 3)
  else if n > 4 && String.ends_with ~suffix:"ed" w then String.sub w 0 (n - 2)
  else if n > 4 && String.ends_with ~suffix:"es" w then String.sub w 0 (n - 2)
  else if n > 3 && String.ends_with ~suffix:"s" w && not (String.ends_with ~suffix:"ss" w) then String.sub w 0 (n - 1)
  else w

let tokenize s =
  let acc = ref [] and b = Buffer.create 24 in
  let flush () =
    if Buffer.length b > 0 then (
      let raw = Buffer.contents b in
      Buffer.clear b;
      if not (is_stop raw) then
        let w = stem raw in
        if not (is_stop w) then acc := w :: !acc)
  in
  for i = 0 to String.length s - 1 do
    let c = Char.lowercase_ascii s.[i] in
    match c with 'a' .. 'z' | '0' .. '9' -> Buffer.add_char b c | _ -> flush ()
  done;
  flush ();
  !acc

let create text_of rows =
  let n = Array.length rows in
  let tmp = Hashtbl.create (max 64 (n * 4)) in
  let dlen = Array.make n 0 and tot = ref 0 in
  for i = 0 to n - 1 do
    let tf = Hashtbl.create 24 and cnt = ref 0 in
    List.iter
      (fun w ->
        incr cnt;
        Hashtbl.replace tf w (1 + Option.value ~default:0 (Hashtbl.find_opt tf w)))
      (tokenize (text_of rows.(i)));
    dlen.(i) <- !cnt;
    tot := !tot + !cnt;
    Hashtbl.iter
      (fun w c -> Hashtbl.replace tmp w ((i, c) :: Option.value ~default:[] (Hashtbl.find_opt tmp w)))
      tf
  done;
  let postings = Hashtbl.create (Hashtbl.length tmp) in
  let idf = Hashtbl.create (Hashtbl.length tmp) in
  let nf = float_of_int (max 1 n) in
  let vlist = ref [] in
  Hashtbl.iter
    (fun w lst ->
      let df = float_of_int (List.length lst) in
      Hashtbl.add idf w (Stdlib.log (((nf -. df +. 0.5) /. (df +. 0.5)) +. 1.0));
      Hashtbl.add postings w (Array.of_list lst);
      if String.length w >= 4 then vlist := w :: !vlist)
    tmp;
  { rows; postings; idf; vocab = Array.of_list !vlist; dlen; avg_dl = max 1.0 (float_of_int !tot /. nf) }

let trigrams w =
  let n = String.length w in
  if n < 3 then [||] else Array.init (n - 2) (fun i -> String.sub w i 3)

let trigram_jaccard a b =
  let la = String.length a and lb = String.length b in
  if abs (la - lb) > 3 then 0.0
  else
    let ta = trigrams a and tb = trigrams b in
    let na = Array.length ta and nb = Array.length tb in
    if na = 0 || nb = 0 then 0.0
    else
      let hits = ref 0 in
      for i = 0 to na - 1 do
        let g = ta.(i) and found = ref false in
        for j = 0 to nb - 1 do if not !found && tb.(j) = g then found := true done;
        if !found then incr hits
      done;
      let union = na + nb - !hits in
      if union <= 0 then 0.0 else float_of_int !hits /. float_of_int union

(* Expand an OOV typo term (e.g. "varada" -> "varnado") against vocab via 3-gram Jaccard *)
let fuzzy_expand idx w =
  if String.length w < 4 then []
  else
    let best = ref [] in
    for i = 0 to Array.length idx.vocab - 1 do
      let cand = idx.vocab.(i) in
      let sim = trigram_jaccard w cand in
      if sim >= 0.34 then best := (cand, sim) :: !best
    done;
    List.sort (fun (_, a) (_, b) -> Float.compare b a) !best
    |> List.filteri (fun i _ -> i < 3)

let topk_weighted ?exclude ~k idx segments =
  let scores = Hashtbl.create 128 in
  let term_weights : (string, float) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (text, wt) ->
      let local_seen = Hashtbl.create 16 in
      List.iter
        (fun w ->
          if not (Hashtbl.mem local_seen w) then (
            Hashtbl.add local_seen w ();
            if Hashtbl.mem idx.postings w then
              let prev = Option.value ~default:0.0 (Hashtbl.find_opt term_weights w) in
              Hashtbl.replace term_weights w (max prev wt)
            else
              List.iter
                (fun (fw, sim) ->
                  let prev = Option.value ~default:0.0 (Hashtbl.find_opt term_weights fw) in
                  Hashtbl.replace term_weights fw (max prev (wt *. sim *. 0.85)))
                (fuzzy_expand idx w)))
        (tokenize text))
    segments;
  Hashtbl.iter
    (fun w wt ->
      match (Hashtbl.find_opt idx.postings w, Hashtbl.find_opt idx.idf w) with
      | Some pl, Some idfv ->
          for i = 0 to Array.length pl - 1 do
            let di, tf = pl.(i) in
            let r = idx.rows.(di) in
            if exclude <> Some (r.entity_type, r.key) then
              let tff = float_of_int tf and dl = float_of_int idx.dlen.(di) in
              let sc = wt *. idfv *. (tff *. 2.5 /. (tff +. 1.5 *. (0.25 +. 0.75 *. (dl /. idx.avg_dl)))) in
              Hashtbl.replace scores di (sc +. Option.value ~default:0.0 (Hashtbl.find_opt scores di))
          done
      | _ -> ())
    term_weights;
  Hashtbl.fold (fun di sc acc -> (di, sc) :: acc) scores []
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
  |> List.filteri (fun i _ -> i < k)
  |> List.map (fun (di, sc) -> (idx.rows.(di), sc))

let topk ?exclude ~k idx query = topk_weighted ?exclude ~k idx [ (query, 1.0) ]

(* Hop-2 bridge retrieval: newly disclosed bridge terms get higher weight (1.5)
   than original question terms (1.1), preventing lexical echoes of Hop 1 from
   starving newly discovered bridge entities like "Otto von Bismarck" or "Hugh Laurie". *)
let topk_bridge ?exclude ~k idx ~question ~bridge_text =
  let q_set = Hashtbl.create 16 in
  List.iter (fun w -> Hashtbl.replace q_set w ()) (tokenize question);
  let scores = Hashtbl.create 128 in
  let term_weights : (string, float) Hashtbl.t = Hashtbl.create 48 in
  let add_term wt w =
    if Hashtbl.mem idx.postings w then
      let prev = Option.value ~default:0.0 (Hashtbl.find_opt term_weights w) in
      Hashtbl.replace term_weights w (max prev wt)
    else
      List.iter (fun (fw, sim) ->
        let prev = Option.value ~default:0.0 (Hashtbl.find_opt term_weights fw) in
        Hashtbl.replace term_weights fw (max prev (wt *. sim *. 0.85))) (fuzzy_expand idx w)
  in
  List.iter (add_term 1.4) (tokenize question);
  List.iter (fun w -> if not (Hashtbl.mem q_set w) then add_term 1.4 w) (tokenize bridge_text);
  Hashtbl.iter
    (fun w wt ->
      match (Hashtbl.find_opt idx.postings w, Hashtbl.find_opt idx.idf w) with
      | Some pl, Some idfv ->
          for i = 0 to Array.length pl - 1 do
            let di, tf = pl.(i) in
            let r = idx.rows.(di) in
            if exclude <> Some (r.entity_type, r.key) then
              let tff = float_of_int tf and dl = float_of_int idx.dlen.(di) in
              let sc = wt *. idfv *. (tff *. 2.5 /. (tff +. 1.5 *. (0.25 +. 0.75 *. (dl /. idx.avg_dl)))) in
              Hashtbl.replace scores di (sc +. Option.value ~default:0.0 (Hashtbl.find_opt scores di))
          done
      | _ -> ())
    term_weights;
  Hashtbl.fold (fun di sc acc -> (di, sc) :: acc) scores []
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
  |> List.filteri (fun i _ -> i < k)
  |> List.map (fun (di, sc) -> (idx.rows.(di), sc))
