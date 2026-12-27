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

let normalize_ws = Semantic_text.normalize_ws
let sanitize_utf8 = Semantic_text.sanitize_utf8
let utf8_trunc = Semantic_text.utf8_trunc
let clean_prose = Semantic_text.clean_prose
let split_markdown_chunks = Semantic_text.split_markdown_chunks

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

let bm25_magic = "BM25V1\000\000"

let load_cached ~cache_path ~fingerprint (rows : Reconstruct.rel_row array) : t option =
  if not (Sys.file_exists cache_path) then None
  else
    try
      let raw = In_channel.with_open_bin cache_path In_channel.input_all in
      let n = String.length raw in
      if n <= 40 || String.sub raw 0 8 <> bm25_magic then None
      else
        let stored_hash = String.sub raw 8 32 in
        let body = String.sub raw 40 (n - 40) in
        if Digest.BLAKE256.string body <> stored_hash then None
        else
          let (fp, nrows, postings, idf, vocab, dlen, avg_dl) :
              string * int * (string, (int * int) array) Hashtbl.t * (string, float) Hashtbl.t * string array * int array * float =
            Marshal.from_string body 0
          in
          if fp = fingerprint && nrows = Array.length rows then Some { rows; postings; idf; vocab; dlen; avg_dl }
          else None
    with _ -> None

let save_cached ~cache_path ~fingerprint (idx : t) =
  try
    let body = Marshal.to_string (fingerprint, Array.length idx.rows, idx.postings, idx.idf, idx.vocab, idx.dlen, idx.avg_dl) [] in
    let hash = Digest.BLAKE256.string body in
    let tmp = Printf.sprintf "%s.tmp.%d" cache_path (Unix.getpid ()) in
    Out_channel.with_open_bin tmp (fun oc -> output_string oc bm25_magic; output_string oc hash; output_string oc body);
    Unix.rename tmp cache_path
  with _ -> ()

let create_cached ~cache_path ~fingerprint text_of rows =
  match load_cached ~cache_path ~fingerprint rows with
  | Some idx -> idx
  | None ->
      let idx = create text_of rows in
      if Array.length rows >= 256 then save_cached ~cache_path ~fingerprint idx;
      idx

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
