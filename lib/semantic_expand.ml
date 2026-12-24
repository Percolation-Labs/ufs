(* Iterated semi-naive semantic graph expansion under a mandatory budget.
   Defers work FIFO on budget exhaustion and confirms paths > 2 judged hops. *)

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

let run_expand widx (req : expand_request) =
  match validate_budget req.budget with
  | Error e -> Error e
  | Ok budget ->
      let snap = Walk_index.snapshot widx in
      let rows_tbl = row_table snap in
      let pool =
        match req.target_type with
        | None -> snap.rows
        | Some t -> List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = t) snap.rows
      in
      let policies = match req.policies with None -> [] | Some ps -> select_rows snap ps in
      let visited_tbl = Hashtbl.create 64 in
      let queued_tbl = Hashtbl.create 64 in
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
      let judgements = ref 0 and considered = ref 0 and rounds = ref 0 in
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
        let seen = Hashtbl.create 16 in
        let out = ref [] in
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
          let rec step_wave = function
            | [] -> process_wave (round_num + 1)
            | (frow, hop) :: wrest ->
                Hashtbl.replace visited_tbl (id_of_row frow) ();
                let fpath = Option.value (Hashtbl.find_opt paths_tbl (id_of_row frow)) ~default:[ frow ] in
                let rec eval_policies = function
                  | [] -> Ok `Cont
                  | pol :: prest ->
                      if !judgements >= budget.max_judgements then (
                        exhausted := true;
                        Queue.add (frow, hop) q;
                        List.iter (fun item -> Queue.add item q) wrest;
                        Ok `Stop)
                      else (
                        incr considered;
                        incr judgements;
                        match
                          Semantic_judge.judge req.judge ~criterion:req.criterion
                            ~known_at:req.known_at ~valid_at:req.valid_at ~rows:[ pol; frow ]
                        with
                        | Error e -> Error e
                        | Ok v ->
                            if v.matched then
                              matches :=
                                { left = pol; right = frow; criterion = req.criterion; verdict = v;
                                  candidate_score = Semantic_judge.lexical_similarity ~criterion:req.criterion pol frow;
                                  hop; via = "policy_wave"; path_confirmed = None }
                                :: !matches;
                            eval_policies prest)
                in
                (match eval_policies policies with
                | Error e -> Error e
                | Ok `Stop -> Ok ()
                | Ok `Cont ->
                    let cands = candidates_for frow in
                    let rec eval_cands = function
                      | [] -> Ok `Cont
                      | (cand, sc, via) :: crest ->
                          if !judgements >= budget.max_judgements then (
                            exhausted := true;
                            Queue.add (frow, hop) q;
                            List.iter (fun item -> Queue.add item q) wrest;
                            Ok `Stop)
                          else (
                            incr considered;
                            incr judgements;
                            match
                              Semantic_judge.judge req.judge ~criterion:req.criterion
                                ~known_at:req.known_at ~valid_at:req.valid_at ~rows:[ frow; cand ]
                            with
                            | Error e -> Error e
                            | Ok v ->
                                if not v.matched then eval_cands crest
                                else
                                  let next_hop = hop + 1 in
                                  let next_path = fpath @ [ cand ] in
                                  let confirmed =
                                    if req.confirm_long_paths && next_hop > 2 then
                                      if !judgements >= budget.max_judgements then (
                                        exhausted := true;
                                        Ok (Some false))
                                      else (
                                        incr judgements;
                                        Result.map (fun cv -> Some cv.Semantic_judge.matched)
                                          (Semantic_judge.judge req.judge ~criterion:req.criterion
                                             ~known_at:req.known_at ~valid_at:req.valid_at ~rows:next_path))
                                    else Ok None
                                  in
                                  (match confirmed with
                                  | Error e -> Error e
                                  | Ok (Some false) -> eval_cands crest
                                  | Ok path_confirmed ->
                                      matches :=
                                        { left = frow; right = cand; criterion = req.criterion; verdict = v;
                                          candidate_score = sc; hop = next_hop; via; path_confirmed }
                                        :: !matches;
                                      enqueue cand next_hop next_path;
                                      eval_cands crest))
                    in
                    (match eval_cands cands with
                    | Error e -> Error e
                    | Ok `Stop -> Ok ()
                    | Ok `Cont -> step_wave wrest))
          in
          step_wave wave)
      in
      (match process_wave 0 with
      | Error e -> Error e
      | Ok () ->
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
              candidates_considered = !considered;
              rounds_completed = !rounds;
              budget_exhausted = !exhausted || not (Queue.is_empty q);
              fixpoint_reached = (not !exhausted) && Queue.is_empty q;
              known_at = req.known_at;
              valid_at = req.valid_at;
              canonical_hash = snap.canonical_hash;
            })
