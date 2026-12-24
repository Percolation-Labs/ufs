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

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack and n = String.lowercase_ascii needle in
  let hl = String.length h and nl = String.length n in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub h i nl = n then true
      else loop (i + 1)
    in
    loop 0

let row_matches_spec (spec : set_spec) (r : Reconstruct.rel_row) =
  let type_ok = match spec.entity_type with None -> true | Some t -> r.entity_type = t in
  let key_ok =
    match spec.keys with
    | [] -> true
    | ks -> List.exists (fun (k : entity_ref) -> k.entity_type = r.entity_type && k.key = r.key) ks
  in
  let field_ok =
    match (spec.field, spec.value) with
    | Some f, Some v -> (
        match f with
        | "entity_type" -> r.entity_type = v | "key" -> r.key = v
        | "author" -> r.author = v | "schema" -> r.schema = v
        | _ -> List.exists (fun (k, vl) -> k = f && vl = v) (Secondary_index.extract_payload_fields r.payload))
    | _ -> true
  in
  let query_ok =
    match spec.query with
    | None -> true
    | Some q -> contains_ci r.key q || contains_ci r.entity_type q || contains_ci r.payload q
  in
  type_ok && key_ok && field_ok && query_ok

let select_rows (snap : Reconstruct.snapshot) (spec : set_spec) =
  List.filter (row_matches_spec spec) snap.rows
  |> List.sort (fun (a : Reconstruct.rel_row) b -> compare (a.entity_type, a.key) (b.entity_type, b.key))

let row_table (snap : Reconstruct.snapshot) =
  let tbl = Hashtbl.create (max 16 (List.length snap.rows)) in
  List.iter (fun r -> Hashtbl.replace tbl (id_of_row r) r) snap.rows;
  tbl

let run_join widx (req : join_request) =
  match validate_budget req.budget with
  | Error e -> Error e
  | Ok budget ->
      let snap = Walk_index.snapshot widx in
      let left_all = select_rows snap req.left in
      let right_all = select_rows snap req.right in
      let threshold = Option.value req.candidate_threshold ~default:0.0 in
      let judgements = ref 0 and considered = ref 0 in
      let matches = ref [] and deferred = ref [] in
      let visited = ref [] and exhausted = ref false in
      let rec eval_left idx = function
        | [] -> Ok ()
        | lrow :: lrest ->
            if idx >= budget.max_frontier || !judgements >= budget.max_judgements then (
              exhausted := true;
              deferred := List.map ref_of_row (lrow :: lrest);
              Ok ())
            else (
              visited := ref_of_row lrow :: !visited;
              let cands =
                List.filter_map
                  (fun rrow ->
                    if id_of_row lrow = id_of_row rrow then None
                    else
                      let sc = Semantic_judge.lexical_similarity ~criterion:req.criterion lrow rrow in
                      if sc >= threshold then Some (rrow, sc) else None)
                  right_all
                |> take_n budget.max_candidates_per_row []
              in
              let rec eval_cands = function
                | [] -> Ok `Done
                | (rrow, sc) :: crest ->
                    if !judgements >= budget.max_judgements then (
                      exhausted := true;
                      deferred := List.map ref_of_row (lrow :: lrest);
                      Ok `Stop)
                    else (
                      incr considered;
                      incr judgements;
                      match
                        Semantic_judge.judge req.judge ~criterion:req.criterion
                          ~known_at:req.known_at ~valid_at:req.valid_at ~rows:[ lrow; rrow ]
                      with
                      | Error e -> Error e
                      | Ok v ->
                          if v.matched then
                            matches :=
                              { left = lrow; right = rrow; criterion = req.criterion; verdict = v;
                                candidate_score = sc; hop = 1; via = "semantic_join"; path_confirmed = None }
                              :: !matches;
                          eval_cands crest)
              in
              match eval_cands cands with
              | Error e -> Error e
              | Ok `Stop -> Ok ()
              | Ok `Done -> eval_left (idx + 1) lrest)
      in
      (match eval_left 0 left_all with
      | Error e -> Error e
      | Ok () ->
          Ok
            {
              matches = List.rev !matches;
              deferred = !deferred;
              visited = List.rev !visited;
              judgements_used = !judgements;
              candidates_considered = !considered;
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
