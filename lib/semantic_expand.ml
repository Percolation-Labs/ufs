(* Iterated semi-naive semantic graph expansion under a mandatory budget.
   Batches policy, candidate-edge, and whole-path judgements per wave via
   Semantic_judge.judge_batch; defers overflow FIFO without dropping work. *)

open Semantic_join

type expand_request = {
  seed : set_spec;
  deferred_in : entity_ref list;
  visited_in : entity_ref list;
  policies : set_spec option;
  target_type : string option;
  criterion : string;
  use_stored_edges : bool;
  direction : Graph_walk.direction;
  edge_kinds : string list;
  candidate_threshold : float option;
  confirm_long_paths : bool;
  budget : budget;
  judge : Semantic_judge.config;
  known_at : int64;
  valid_at : int64;
  include_payload : bool;
}

let ( let* ) = Result.bind

let run_expand widx (req : expand_request) =
  let* budget = validate_budget req.budget in
  let snap = Walk_index.snapshot widx in
  let rows_tbl = row_table snap in
  let pool =
    match req.target_type with
    | None -> snap.rows
    | Some t -> List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = t) snap.rows
  in
  let policies = match req.policies with None -> [] | Some ps -> select_rows snap ps in
  let visited_tbl = Hashtbl.create 64 and queued_tbl = Hashtbl.create 64 in
  let paths_tbl : (string * string, Reconstruct.rel_row list) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun r -> Hashtbl.replace visited_tbl (id_of_ref r) ()) req.visited_in;
  let q : (Reconstruct.rel_row * int) Queue.t = Queue.create () in
  let enqueue row hop path =
    let id = id_of_row row in
    if not (Hashtbl.mem visited_tbl id || Hashtbl.mem queued_tbl id) then (
      Hashtbl.replace queued_tbl id ();
      Hashtbl.replace paths_tbl id path;
      Queue.add (row, hop) q)
  in
  let initial_rows =
    if req.deferred_in <> [] then
      List.filter_map (fun rf -> Hashtbl.find_opt rows_tbl (id_of_ref rf)) req.deferred_in
    else select_rows snap req.seed
  in
  List.iter (fun r -> enqueue r 0 [ r ]) initial_rows;
  let judgements = ref 0 and eval_calls = ref 0 and considered = ref 0 and rounds = ref 0 in
  let matches = ref [] and exhausted = ref false in
  let threshold = Option.value req.candidate_threshold ~default:0.0 in
  let stored_neighbors (r : Reconstruct.rel_row) =
    if not req.use_stored_edges then []
    else
      let exp =
        Walk_index.expand ~direction:req.direction ~edge_kinds:req.edge_kinds
          ~limit:budget.max_candidates_per_row ~include_payload:false widx
          ~start_type:r.entity_type ~start_key:r.key ~max_depth:1
      in
      List.filter_map
        (fun (ns : Graph_walk.node_summary) ->
          if ns.entity_type = r.entity_type && ns.key = r.key then None
          else Hashtbl.find_opt rows_tbl (ns.entity_type, ns.key))
        exp.nodes
  in
  let candidates_for (r : Reconstruct.rel_row) =
    let seen = Hashtbl.create 16 and out = ref [] in
    List.iter
      (fun nb ->
        let id = id_of_row nb in
        if not (Hashtbl.mem visited_tbl id || Hashtbl.mem seen id) then (
          Hashtbl.replace seen id ();
          out := (nb, 1.0, "stored_edge") :: !out))
      (stored_neighbors r);
    (match req.candidate_threshold with
    | None when req.use_stored_edges -> ()
    | _ ->
        List.iter
          (fun cand ->
            let id = id_of_row cand in
            if id <> id_of_row r && not (Hashtbl.mem visited_tbl id || Hashtbl.mem seen id) then
              let sc = Semantic_judge.lexical_similarity ~criterion:req.criterion r cand in
              if sc >= threshold then (
                Hashtbl.replace seen id ();
                out := (cand, sc, "semantic_threshold") :: !out))
          pool);
    List.rev !out |> take_n budget.max_candidates_per_row []
  in
  let run_batch items =
    let* br =
      Semantic_judge.judge_batch req.judge ~criterion:req.criterion
        ~known_at:req.known_at ~valid_at:req.valid_at ~items
    in
    judgements := !judgements + List.length items;
    eval_calls := !eval_calls + br.evaluator_calls;
    Ok br.verdicts
  in
  let requeue_rest items =
    exhausted := true;
    List.iter (fun item -> Queue.add item q) items
  in
  let rec process_wave round_num =
    if Queue.is_empty q then Ok ()
    else if round_num >= budget.max_rounds || !judgements >= budget.max_judgements then (
      exhausted := true;
      Ok ())
    else (
      incr rounds;
      let rec pop_batch acc n =
        if n <= 0 || Queue.is_empty q then List.rev acc
        else pop_batch (Queue.pop q :: acc) (n - 1)
      in
      let wave = pop_batch [] budget.max_frontier in
      (* 1. Collect wave policy pairs up to remaining budget *)
      let pol_pairs = ref [] and active_wave = ref [] and pol_planned = ref 0 in
      let rec plan_policies = function
        | [] -> ()
        | ((frow, hop) as item) :: wrest ->
            let need = List.length policies in
            if need > 0 && !judgements + !pol_planned + need > budget.max_judgements then
              requeue_rest (item :: wrest)
            else (
              Hashtbl.replace visited_tbl (id_of_row frow) ();
              active_wave := item :: !active_wave;
              List.iter (fun pol -> pol_pairs := (pol, frow, hop) :: !pol_pairs; incr pol_planned) policies;
              plan_policies wrest)
      in
      plan_policies wave;
      let pol_list = List.rev !pol_pairs and active = List.rev !active_wave in
      considered := !considered + List.length pol_list;
      let* pol_verdicts = run_batch (List.map (fun (pol, frow, _) -> [ pol; frow ]) pol_list) in
      List.iter2
        (fun (pol, frow, hop) (v : Semantic_judge.verdict) ->
          if v.matched then
            matches :=
              { left = pol; right = frow; criterion = req.criterion; verdict = v;
                candidate_score = Semantic_judge.lexical_similarity ~criterion:req.criterion pol frow;
                hop; via = "policy_wave"; path_confirmed = None }
              :: !matches)
        pol_list pol_verdicts;
      (* 2. Collect wave candidate edges up to remaining budget *)
      let edge_cands = ref [] and edge_planned = ref 0 in
      let rec plan_edges = function
        | [] -> ()
        | ((frow, hop) as item) :: wrest ->
            let fpath = Option.value (Hashtbl.find_opt paths_tbl (id_of_row frow)) ~default:[ frow ] in
            let cands = candidates_for frow in
            let rem = budget.max_judgements - !judgements - !edge_planned in
            if List.length cands > rem then (
              let fit = take_n rem [] cands in
              List.iter (fun (cand, sc, via) -> edge_cands := (frow, cand, sc, via, hop, fpath) :: !edge_cands; incr edge_planned) fit;
              requeue_rest (item :: wrest))
            else (
              List.iter (fun (cand, sc, via) -> edge_cands := (frow, cand, sc, via, hop, fpath) :: !edge_cands; incr edge_planned) cands;
              plan_edges wrest)
      in
      plan_edges active;
      let edges = List.rev !edge_cands in
      considered := !considered + List.length edges;
      let* edge_verdicts = run_batch (List.map (fun (f, c, _, _, _, _) -> [ f; c ]) edges) in
      let short_acc = ref [] and long_acc = ref [] in
      List.iter2
        (fun (frow, cand, sc, via, hop, fpath) (v : Semantic_judge.verdict) ->
          if v.matched then
            let next_hop = hop + 1 and next_path = fpath @ [ cand ] in
            if req.confirm_long_paths && next_hop > 2 then
              long_acc := (frow, cand, sc, via, next_hop, next_path, v) :: !long_acc
            else short_acc := (frow, cand, sc, via, next_hop, next_path, v) :: !short_acc)
        edges edge_verdicts;
      List.iter
        (fun (frow, cand, sc, via, next_hop, next_path, v) ->
          matches :=
            { left = frow; right = cand; criterion = req.criterion; verdict = v;
              candidate_score = sc; hop = next_hop; via; path_confirmed = None }
            :: !matches;
          enqueue cand next_hop next_path)
        (List.rev !short_acc);
      (* 3. Batch whole-path confirmations for paths > 2 judged hops *)
      let long_all = List.rev !long_acc in
      let rem_confirm = max 0 (budget.max_judgements - !judgements) in
      let long_fit = take_n rem_confirm [] long_all in
      if List.length long_fit < List.length long_all then exhausted := true;
      let* confirm_verdicts = run_batch (List.map (fun (_, _, _, _, _, path, _) -> path) long_fit) in
      List.iter2
        (fun (frow, cand, sc, via, next_hop, next_path, v) (cv : Semantic_judge.verdict) ->
          if cv.matched then (
            matches :=
              { left = frow; right = cand; criterion = req.criterion; verdict = v;
                candidate_score = sc; hop = next_hop; via; path_confirmed = Some true }
              :: !matches;
            enqueue cand next_hop next_path))
        long_fit confirm_verdicts;
      process_wave (round_num + 1))
  in
  let* () = process_wave 0 in
  let deferred = ref [] in
  Queue.iter (fun (r, _) -> deferred := ref_of_row r :: !deferred) q;
  let visited =
    Hashtbl.fold (fun (t, k) () acc -> { entity_type = t; key = k } :: acc) visited_tbl []
    |> List.sort compare
  in
  Ok
    {
      matches = List.rev !matches;
      deferred = List.rev !deferred;
      visited;
      judgements_used = !judgements;
      evaluator_calls = !eval_calls;
      candidates_considered = !considered;
      rounds_completed = !rounds;
      budget_exhausted = !exhausted || not (Queue.is_empty q);
      fixpoint_reached = (not !exhausted) && Queue.is_empty q;
      known_at = req.known_at;
      valid_at = req.valid_at;
      canonical_hash = snap.canonical_hash;
    }
