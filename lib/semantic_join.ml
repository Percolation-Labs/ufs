(* Bounded semantic joins (L ⋈_c R) over a bitemporal Recollect snapshot.
   Pure OCaml stdlib, zero external dependencies. *)

open Http_json

type entity_ref = {
  entity_type : string;
  key : string;
}

type set_spec = {
  entity_type : string option;
  field : string option;
  value : string option;
  query : string option;
  keys : entity_ref list;
}

type budget = {
  max_judgements : int;
  max_frontier : int;
  max_rounds : int;
  max_candidates_per_row : int;
}

type sink_spec = {
  entity_type : string;
  schema : string;
  author : string;
  left_edge_kind : string;
  right_edge_kind : string;
}

type join_request = {
  left : set_spec;
  right : set_spec;
  criterion : string;
  candidate_threshold : float option;
  budget : budget;
  judge : Semantic_judge.config;
  known_at : int64;
  valid_at : int64;
  include_payload : bool;
}

type matched_pair = {
  left : Reconstruct.rel_row;
  right : Reconstruct.rel_row;
  criterion : string;
  verdict : Semantic_judge.verdict;
  candidate_score : float;
  hop : int;
  via : string;
  path_confirmed : bool option;
}

type run_result = {
  matches : matched_pair list;
  deferred : entity_ref list;
  visited : entity_ref list;
  judgements_used : int;
  evaluator_calls : int;
  candidates_considered : int;
  rounds_completed : int;
  budget_exhausted : bool;
  fixpoint_reached : bool;
  known_at : int64;
  valid_at : int64;
  canonical_hash : string;
}

let ref_of_row (r : Reconstruct.rel_row) = { entity_type = r.entity_type; key = r.key }
let id_of_row (r : Reconstruct.rel_row) = (r.entity_type, r.key)
let id_of_ref (r : entity_ref) = (r.entity_type, r.key)

let rec take_n n acc = function
  | _ when n <= 0 -> List.rev acc
  | [] -> List.rev acc
  | x :: xs -> take_n (n - 1) (x :: acc) xs

let validate_budget (b : budget) =
  if b.max_judgements < 1 || b.max_judgements > 10000 then
    Error "budget.max_judgements must be between 1 and 10000"
  else if b.max_frontier < 1 || b.max_frontier > 1000 then
    Error "budget.max_frontier must be between 1 and 1000"
  else if b.max_rounds < 1 || b.max_rounds > 32 then
    Error "budget.max_rounds must be between 1 and 32"
  else if b.max_candidates_per_row < 1 || b.max_candidates_per_row > 1000 then
    Error "budget.max_candidates_per_row must be between 1 and 1000"
  else Ok b

let ascii_lower c =
  if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c

let contains_ci haystack needle_lc =
  let hl = String.length haystack and nl = String.length needle_lc in
  if nl = 0 then true
  else if nl > hl then false
  else
    let n0 = String.unsafe_get needle_lc 0 and last = hl - nl in
    let rec m i j =
      j = nl || (ascii_lower (String.unsafe_get haystack (i + j)) = String.unsafe_get needle_lc j && m i (j + 1))
    in
    let rec loop i = i <= last && ((ascii_lower (String.unsafe_get haystack i) = n0 && m i 1) || loop (i + 1)) in
    loop 0

let row_matches_spec ~query_lc (spec : set_spec) (r : Reconstruct.rel_row) =
  (match spec.entity_type with None -> true | Some t -> r.entity_type = t)
  && (match spec.keys with [] -> true | ks -> List.exists (fun (k : entity_ref) -> k.entity_type = r.entity_type && k.key = r.key) ks)
  && (match (spec.field, spec.value) with
      | Some "entity_type", Some v -> r.entity_type = v | Some "key", Some v -> r.key = v
      | Some "author", Some v -> r.author = v | Some "schema", Some v -> r.schema = v
      | Some f, Some v -> List.exists (fun (k, vl) -> k = f && vl = v) (Secondary_index.extract_payload_fields r.payload)
      | _ -> true)
  && match query_lc with None -> true | Some q -> contains_ci r.payload q || contains_ci r.key q || contains_ci r.entity_type q

let select_rows (snap : Reconstruct.snapshot) (spec : set_spec) =
  let query_lc = Option.map String.lowercase_ascii spec.query in
  List.filter (row_matches_spec ~query_lc spec) snap.rows
  |> List.sort (fun (a : Reconstruct.rel_row) b -> compare (a.entity_type, a.key) (b.entity_type, b.key))

let row_table (snap : Reconstruct.snapshot) =
  let tbl = Hashtbl.create (max 16 (List.length snap.rows)) in
  List.iter (fun r -> Hashtbl.replace tbl (id_of_row r) r) snap.rows;
  tbl

let select_rows_fast widx (spec : set_spec) =
  let snap = Walk_index.snapshot widx in
  let query_lc = Option.map String.lowercase_ascii spec.query in
  let base =
    if spec.keys <> [] then
      List.filter_map (fun (k : entity_ref) -> Walk_index.find_row widx ~entity_type:k.entity_type ~key:k.key) spec.keys
    else
      match spec.entity_type with
      | Some et -> Walk_index.rows_of_type widx et
      | None -> snap.rows
  in
  if Option.is_none spec.field && Option.is_none spec.query && spec.keys = [] then base
  else
    List.filter (row_matches_spec ~query_lc spec) base
    |> List.sort (fun (a : Reconstruct.rel_row) b -> compare (a.entity_type, a.key) (b.entity_type, b.key))

let run_join widx (req : join_request) =
  match validate_budget req.budget with
  | Error e -> Error e
  | Ok budget ->
      let snap = Walk_index.snapshot widx in
      let left_all = select_rows_fast widx req.left in
      let threshold = Option.value req.candidate_threshold ~default:0.0 in
      let need_sim = threshold > 0.0 in
      let simple_right =
        req.right.keys = [] && Option.is_none req.right.field && Option.is_none req.right.query
      in
      let right_all = if need_sim && simple_right then [] else select_rows_fast widx req.right in
      let allowed_right_ids =
        if need_sim && not simple_right then (
          let tbl = Hashtbl.create (max 16 (List.length right_all)) in
          List.iter
            (fun (r : Reconstruct.rel_row) ->
              match Walk_index.row_index_of widx ~entity_type:r.entity_type ~key:r.key with
              | Some rid -> Hashtbl.replace tbl rid ()
              | None -> ())
            right_all;
          Some tbl)
        else None
      in
      let ti_opt = if need_sim then Some (Walk_index.text_index widx) else None in
      let pending = ref [] and deferred = ref [] in
      let visited = ref [] and exhausted = ref false and planned = ref 0 in
      let rec collect_left idx = function
        | [] -> ()
        | lrow :: lrest ->
            if idx >= budget.max_frontier || !planned >= budget.max_judgements then (
              exhausted := true;
              deferred := List.map ref_of_row (lrow :: lrest))
            else (
              let lid = id_of_row lrow in
              let cands =
                match ti_opt with
                | Some ti ->
                    Walk_text_index.semantic_candidates ?entity_type:req.right.entity_type
                      ?allowed_ids:allowed_right_ids ~criterion:req.criterion ~source:lrow
                      ~threshold ~limit:budget.max_candidates_per_row ti
                | None ->
                    let rec pick acc n = function
                      | [] -> List.rev acc
                      | _ when n <= 0 -> List.rev acc
                      | rrow :: tl -> if id_of_row rrow = lid then pick acc n tl else pick ((rrow, 1.0) :: acc) (n - 1) tl
                    in
                    pick [] budget.max_candidates_per_row right_all
              in
              let rem = budget.max_judgements - !planned in
              if List.length cands > rem then (
                let fit = take_n rem [] cands in
                List.iter (fun (rrow, sc) -> pending := (lrow, rrow, sc) :: !pending; incr planned) fit;
                exhausted := true;
                deferred := List.map ref_of_row (lrow :: lrest))
              else (
                visited := ref_of_row lrow :: !visited;
                List.iter (fun (rrow, sc) -> pending := (lrow, rrow, sc) :: !pending; incr planned) cands;
                collect_left (idx + 1) lrest))
      in
      collect_left 0 left_all;
      let pairs = List.rev !pending in
      let items = List.map (fun (lrow, rrow, _) -> [ lrow; rrow ]) pairs in
      (match
         Semantic_judge.judge_batch req.judge ~criterion:req.criterion
           ~known_at:req.known_at ~valid_at:req.valid_at ~items
       with
      | Error e -> Error e
      | Ok { verdicts; evaluator_calls } ->
          let matches =
            List.fold_left2
              (fun acc (lrow, rrow, sc) (v : Semantic_judge.verdict) ->
                if not v.matched then acc
                else
                  { left = lrow; right = rrow; criterion = req.criterion; verdict = v;
                    candidate_score = sc; hop = 1; via = "semantic_join"; path_confirmed = None }
                  :: acc)
              [] pairs verdicts
            |> List.rev
          in
          Ok
            {
              matches;
              deferred = !deferred;
              visited = List.rev !visited;
              judgements_used = List.length pairs;
              evaluator_calls;
              candidates_considered = List.length pairs;
              rounds_completed = 1;
              budget_exhausted = !exhausted;
              fixpoint_reached = not !exhausted;
              known_at = req.known_at;
              valid_at = req.valid_at;
              canonical_hash = snap.canonical_hash;
            })

let sink_inputs ~default_stream ~now_ms (sink : sink_spec) (res : run_result) =
  List.mapi
    (fun idx (m : matched_pair) ->
      let key = Printf.sprintf "%s:%s__%s:%s" m.left.entity_type m.left.key m.right.entity_type m.right.key in
      let req_id = Printf.sprintf "sem-%Ld-%d-%s" res.known_at idx key in
      let payload =
        json_to_string
          (JObject
             [
               ("criterion", JString m.criterion);
               ("label", JString m.verdict.label);
               ("probability", JFloat m.verdict.probability);
               ("model", JString m.verdict.model);
               ("candidate_score", JFloat m.candidate_score);
               ("hop", JInt (Int64.of_int m.hop));
               ("via", JString m.via);
               ("known_at", JInt res.known_at);
               ("valid_at", JInt res.valid_at);
               ("left_type", JString m.left.entity_type);
               ("left_key", JString m.left.key);
               ("left_rev", JInt m.left.rev);
               ("right_type", JString m.right.entity_type);
               ("right_key", JString m.right.key);
               ("right_rev", JInt m.right.rev);
             ])
      in
      let refs =
        [
          { Frame.edge_kind = sink.left_edge_kind; target_stream = default_stream;
            target_type = m.left.entity_type; target_key = m.left.key; target_rev = Some m.left.rev };
          { Frame.edge_kind = sink.right_edge_kind; target_stream = default_stream;
            target_type = m.right.entity_type; target_key = m.right.key; target_rev = Some m.right.rev };
        ]
      in
      {
        Disk_store.request_id = req_id;
        commit_ts_ms = now_ms;
        valid_from_ms = now_ms;
        valid_to_ms = None;
        entity_type = sink.entity_type;
        key;
        kind = Frame.Live;
        schema = sink.schema;
        author = sink.author;
        basis = [];
        refs;
        payload;
        expected_rev = None;
        expected_lsn = None;
      })
    res.matches
