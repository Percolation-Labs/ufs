(* Stateless typed decision-model judge for bounded semantic joins & expansion.
   Batches candidate judgements for Jev System One (deduplicated state.entities
   + multi-question noul map) and custom HTTP evaluators. *)

open Http_json

type verdict = {
  matched : bool;
  label : string;
  probability : float;
  model : string;
}

type batch_result = {
  verdicts : verdict list;
  evaluator_calls : int;
}

type config =
  | Lexical of { min_probability : float }
  | Jev of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      batch_size : int;
      auth_header : string option;
    }
  | Http of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      batch_size : int;
      auth_header : string option;
    }
  | Custom of (criterion:string -> rows:Reconstruct.rel_row list -> (verdict, string) result)

let default_jev_url = "https://api.typesafe.ai/v1/systemone"
let default_batch_size = 16

type token_set = (string, unit) Hashtbl.t

let tokenize s : token_set =
  let tbl = Hashtbl.create 32 and buf = Buffer.create 24 in
  let flush () =
    if Buffer.length buf >= 2 then Hashtbl.replace tbl (Buffer.contents buf) ();
    Buffer.clear buf
  in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char buf c else flush ())
    s;
  flush ();
  tbl

let tokenize_text = tokenize

let collect_json_values buf j =
  let rec walk = function
    | JString s -> Buffer.add_char buf ' '; Buffer.add_string buf s
    | JInt n -> Buffer.add_char buf ' '; Buffer.add_string buf (Int64.to_string n)
    | JFloat f -> Buffer.add_char buf ' '; Buffer.add_string buf (Printf.sprintf "%g" f)
    | JBool b -> Buffer.add_char buf ' '; Buffer.add_string buf (if b then "true" else "false")
    | JNull -> ()
    | JArray xs -> List.iter walk xs
    | JObject fs -> List.iter (fun (_, v) -> walk v) fs
  in
  walk j

let row_text (r : Reconstruct.rel_row) =
  let buf = Buffer.create 128 in
  Buffer.add_string buf r.key;
  (match Json_parser.parse r.payload with
  | Ok j -> collect_json_values buf j
  | Error _ -> Buffer.add_char buf ' '; Buffer.add_string buf r.payload);
  Buffer.contents buf

let tokenize_row (r : Reconstruct.rel_row) : token_set = tokenize (row_text r)

let jaccard a b =
  let sa = Hashtbl.length a and sb = Hashtbl.length b in
  if sa = 0 || sb = 0 then 0.0
  else
    let hits = Hashtbl.fold (fun k () acc -> if Hashtbl.mem b k then acc + 1 else acc) a 0 in
    let union = sa + sb - hits in
    if union <= 0 then 0.0 else float_of_int hits /. float_of_int union

let similarity_tokens ~criterion_tokens:tc ta tb =
  let base = jaccard ta tb in
  if base <= 0.0 then 0.0
  else
    let boost =
      if Hashtbl.length tc = 0 then 0.0
      else
        let both_c = Hashtbl.fold (fun k () acc -> if Hashtbl.mem ta k && Hashtbl.mem tb k then acc + 1 else acc) tc 0 in
        0.15 *. (float_of_int both_c /. float_of_int (Hashtbl.length tc))
    in
    min 1.0 (base +. boost)

let lexical_similarity ~criterion (left : Reconstruct.rel_row) (right : Reconstruct.rel_row) =
  similarity_tokens ~criterion_tokens:(tokenize criterion) (tokenize_row left) (tokenize_row right)

let judge_lexical ~min_probability ~criterion ~rows =
  match rows with
  | [] -> { matched = false; label = "no_match"; probability = 0.0; model = "lexical-v1" }
  | [ single ] ->
      let s = jaccard (tokenize criterion) (tokenize (row_text single)) in
      let matched = s >= min_probability in
      { matched; label = (if matched then "match" else "no_match"); probability = s; model = "lexical-v1" }
  | first :: rest ->
      let rec pair_min prev acc = function
        | [] -> acc
        | next :: tl -> pair_min next (min acc (lexical_similarity ~criterion prev next)) tl
      in
      let prob = pair_min first 1.0 rest in
      let matched = prob >= min_probability in
      { matched; label = (if matched then "match" else "no_match"); probability = prob; model = "lexical-v1" }

let row_to_json (r : Reconstruct.rel_row) =
  let payload_j = match Json_parser.parse r.payload with Ok j -> j | Error _ -> JString r.payload in
  JObject
    [
      ("entity_type", JString r.entity_type); ("key", JString r.key);
      ("rev", JInt r.rev); ("lsn", JInt r.lsn);
      ("payload", payload_j);
    ]

let clamp01 f = min 1.0 (max 0.0 f)

let jfloat_assoc k fs =
  match List.assoc_opt k fs with
  | Some (JFloat f) -> Some f
  | Some (JInt n) -> Some (Int64.to_float n)
  | _ -> None

let parse_verdict_obj ~default_model ~min_probability = function
  | JObject fs ->
      let model =
        match List.assoc_opt "model" fs with
        | Some (JString s) when String.trim s <> "" -> String.trim s
        | _ -> default_model
      in
      (match jfloat_assoc "noul" fs with
      | Some p ->
          let prob = clamp01 p in
          let matched = prob >= min_probability in
          Ok { matched; label = (if matched then "match" else "no_match"); probability = prob; model }
      | None ->
          let selected =
            match List.assoc_opt "selected" fs with
            | Some (JString s) -> String.trim s
            | _ -> (match List.assoc_opt "choice" fs with Some (JString s) -> String.trim s | _ -> "")
          in
          let prob_opt =
            match List.assoc_opt "probabilities" fs with
            | Some (JObject ps) -> (
                match jfloat_assoc "match" ps with
                | Some f -> Some f
                | None -> if selected <> "" then jfloat_assoc selected ps else None)
            | _ -> jfloat_assoc "probability" fs
          in
          let prob = clamp01 (Option.value prob_opt ~default:(if selected = "match" then 1.0 else 0.0)) in
          let label = if selected <> "" then selected else if prob >= min_probability then "match" else "no_match" in
          let matched = (label = "match" || label = "true" || label = "yes") && prob >= min_probability in
          Ok { matched; label; probability = prob; model })
  | _ -> Error "evaluator verdict must be a JSON object"

let rec chunk_list size xs =
  let size = max 1 size in
  let rec take n acc rest =
    if n <= 0 then (List.rev acc, rest)
    else match rest with [] -> (List.rev acc, []) | h :: tl -> take (n - 1) (h :: acc) tl
  in
  match xs with
  | [] -> []
  | _ -> let hd, tl = take size [] xs in hd :: chunk_list size tl

let parse_answers_map ~default_model ~min_probability ans qids =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | qid :: rest -> (
        match List.assoc_opt qid ans with
        | None -> Error ("evaluator response missing answer for " ^ qid)
        | Some obj -> (
            match parse_verdict_obj ~default_model ~min_probability obj with
            | Error e -> Error e
            | Ok v -> loop (v :: acc) rest))
  in
  loop [] qids

let jev_chunk ~url ~model ~min_probability ~timeout_s ~auth_header ~criterion ~known_at ~valid_at chunk =
  let ent_ids = Hashtbl.create 32 and ent_list = ref [] and next_id = ref 0 in
  let intern (r : Reconstruct.rel_row) =
    let k = (r.entity_type, r.key, r.rev) in
    match Hashtbl.find_opt ent_ids k with
    | Some id -> id
    | None ->
        let id = "e" ^ string_of_int !next_id in
        incr next_id;
        Hashtbl.replace ent_ids k id;
        ent_list := (id, row_to_json r) :: !ent_list;
        id
  in
  let q_entries =
    List.mapi
      (fun idx rows ->
        let qid = "q" ^ string_of_int idx and eids = List.map intern rows in
        let instr =
          match eids with
          | [ a; b ] -> Printf.sprintf "Under criterion, does %s match %s?" a b
          | [ a ] -> Printf.sprintf "Under criterion, does %s satisfy the criterion?" a
          | _ -> Printf.sprintf "Under criterion, does the full path [%s] hold as a whole?" (String.concat " -> " eids)
        in
        (qid, JObject [ ("type", JString "noul"); ("instructions", JString instr) ]))
      chunk
  in
  let req_json =
    JObject
      [
        ("model", JString model);
        ("state", JObject [ ("criterion", JString criterion); ("known_at", JInt known_at); ("valid_at", JInt valid_at); ("entities", JObject (List.rev !ent_list)) ]);
        ("questions", JObject q_entries);
      ]
  in
  match Semantic_http.post_json ~url ~timeout_s ~auth_header (json_to_string req_json) with
  | Error e -> Error e
  | Ok body -> (
      match Json_parser.parse body with
      | Error e -> Error ("invalid Jev JSON: " ^ e)
      | Ok (JObject fs) -> (
          let resp_model = match List.assoc_opt "model" fs with Some (JString s) when String.trim s <> "" -> String.trim s | _ -> model in
          match List.assoc_opt "answers" fs with
          | Some (JObject ans) -> parse_answers_map ~default_model:resp_model ~min_probability ans (List.map fst q_entries)
          | _ -> Error "Jev response missing 'answers' object")
      | Ok _ -> Error "Jev response must be a JSON object")

let http_chunk ~url ~model ~min_probability ~timeout_s ~auth_header ~criterion ~known_at ~valid_at chunk =
  let item_entries =
    List.mapi (fun idx rows -> let qid = "q" ^ string_of_int idx in (qid, JObject [ ("id", JString qid); ("rows", JArray (List.map row_to_json rows)) ])) chunk
  in
  let req_json =
    JObject
      [ ("model", JString model); ("criterion", JString criterion); ("known_at", JInt known_at); ("valid_at", JInt valid_at);
        ("options", JArray [ JString "match"; JString "no_match" ]); ("items", JArray (List.map snd item_entries)) ]
  in
  match Semantic_http.post_json ~url ~timeout_s ~auth_header (json_to_string req_json) with
  | Error e -> Error e
  | Ok body -> (
      match Json_parser.parse body with
      | Error e -> Error ("invalid evaluator JSON: " ^ e)
      | Ok (JObject fs as root) -> (
          let resp_model = match List.assoc_opt "model" fs with Some (JString s) when String.trim s <> "" -> String.trim s | _ -> model in
          match (List.assoc_opt "answers" fs, List.assoc_opt "results" fs) with
          | Some (JObject ans), _ -> parse_answers_map ~default_model:resp_model ~min_probability ans (List.map fst item_entries)
          | _, Some (JArray arr) ->
              if List.length arr <> List.length chunk then Error "evaluator 'results' length mismatch"
              else
                let rec loop acc = function
                  | [] -> Ok (List.rev acc)
                  | obj :: rest -> (match parse_verdict_obj ~default_model:resp_model ~min_probability obj with Error e -> Error e | Ok v -> loop (v :: acc) rest)
                in
                loop [] arr
          | _ when List.length chunk = 1 -> Result.map (fun v -> [ v ]) (parse_verdict_obj ~default_model:resp_model ~min_probability root)
          | _ -> Error "batched evaluator response must contain 'answers' object or 'results' array")
      | Ok _ -> Error "evaluator response must be a JSON object")

let run_chunks ~batch_size items f =
  let rec loop acc calls = function
    | [] -> Ok { verdicts = List.concat (List.rev acc); evaluator_calls = calls }
    | ch :: rest -> (match f ch with Error e -> Error e | Ok vs -> loop (vs :: acc) (calls + 1) rest)
  in
  loop [] 0 (chunk_list batch_size items)

let judge_batch cfg ~criterion ~known_at ~valid_at ~items =
  if items = [] then Ok { verdicts = []; evaluator_calls = 0 }
  else
    match cfg with
    | Lexical { min_probability } ->
        Ok { verdicts = List.map (fun rows -> judge_lexical ~min_probability ~criterion ~rows) items; evaluator_calls = 1 }
    | Custom fn ->
        let rec loop acc = function
          | [] -> Ok { verdicts = List.rev acc; evaluator_calls = List.length items }
          | rows :: rest -> (match fn ~criterion ~rows with Error e -> Error e | Ok v -> loop (v :: acc) rest)
        in
        loop [] items
    | Jev { url; model; min_probability; timeout_s; batch_size; auth_header } ->
        run_chunks ~batch_size items (jev_chunk ~url ~model ~min_probability ~timeout_s ~auth_header ~criterion ~known_at ~valid_at)
    | Http { url; model; min_probability; timeout_s; batch_size; auth_header } ->
        run_chunks ~batch_size items (http_chunk ~url ~model ~min_probability ~timeout_s ~auth_header ~criterion ~known_at ~valid_at)

let judge cfg ~criterion ~known_at ~valid_at ~rows =
  match judge_batch cfg ~criterion ~known_at ~valid_at ~items:[ rows ] with
  | Error e -> Error e
  | Ok { verdicts = [ v ]; _ } -> Ok v
  | Ok _ -> Error "unexpected empty verdict"
