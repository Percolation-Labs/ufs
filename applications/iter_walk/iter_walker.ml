(* Iterated agent graph walker over Recollect HTTP (/v1/catalog, /v1/index,
   /v1/graph, /v1/entity, /v1/history) with frontier backtracking and witness
   verification. *)

open Recollect
open Http_json

type node_ref = { entity_type : string; key : string }

type witness_item = {
  entity_type : string; key : string; rev : int64; lsn : int64;
  role : string; payload : string;
}

type step_trace = { step : int; op : string; target : string; detail : string }

type verdict =
  | Complete of { summary : string; witness : witness_item list; retracted_leads : node_ref list }
  | Incomplete of { reason : string; remaining_frontier : node_ref list; retracted_leads : node_ref list }
  | Absent_in_scope of { closed_scope : string; retracted_leads : node_ref list }

type walk_report = {
  question : string; known_at : int64; valid_at : int64; snapshot_hash : string;
  budget : int; expansions_used : int; http_calls : int;
  steps : step_trace list; verdict : verdict;
}

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> ""
let jint k j = match jfield k j with Some (JInt n) -> n | _ -> 0L
let jbool k j = match jfield k j with Some (JBool b) -> b | _ -> false
let jarr k j = match jfield k j with Some (JArray xs) -> xs | _ -> []

let contains_ci ~hay ~needle =
  let h = String.lowercase_ascii hay and n = String.lowercase_ascii needle in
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

let get_ok ?token ~url ~path http_calls =
  incr http_calls;
  match Walk_scenario.get_json ?token ~url ~path () with
  | Ok (200, j) -> j
  | Ok (code, j) -> failwith (Printf.sprintf "GET %s -> HTTP %d: %s" path code (json_to_string j))
  | Error e -> failwith (Printf.sprintf "GET %s failed: %s" path e)

(* Priority heuristic (policy pi): prefer high-signal operational edges over
   low-signal distractors; lower score = expanded sooner. *)
let edge_priority ~edge_kind ~neighbor_type ~preview =
  let base =
    match (edge_kind, neighbor_type) with
    | "mitigates", "decision" | "supersedes", "decision" -> 1
    | "affects", "advisory" -> 2
    | "pinpoints", "package" | "impacts", "service" -> 3
    | "depends_on", "package" -> 4
    | "applies_to", "decision" -> 5
    | "supports", "evidence" -> 6
    | "cites", "claim" -> 7
    | "authorized_by", "objective" -> 8
    | "calls", "service" -> 9
    | _ -> 12
  in
  if contains_ci ~hay:preview ~needle:"critical" || contains_ci ~hay:preview ~needle:"superseded" then
    max 0 (base - 2)
  else base

let hydrate_node ?token ~url ~known_at ~valid_at http_calls role (n : node_ref) =
  let path =
    Printf.sprintf "/v1/entity?type=%s&key=%s&known_at=%Ld&valid_at=%Ld"
      (Walk_scenario.url_encode n.entity_type) (Walk_scenario.url_encode n.key) known_at valid_at
  in
  let j = get_ok ?token ~url ~path http_calls in
  let row = match jfield "row" j with Some r -> r | None -> j in
  {
    entity_type = n.entity_type; key = n.key;
    rev = jint "rev" row; lsn = jint "lsn" row;
    role; payload = jstr "payload" row;
  }

let check_history ?token ~url ~known_at http_calls (n : node_ref) =
  let path =
    Printf.sprintf "/v1/history?type=%s&key=%s&known_at=%Ld"
      (Walk_scenario.url_encode n.entity_type) (Walk_scenario.url_encode n.key) known_at
  in
  let j = get_ok ?token ~url ~path http_calls in
  List.length (jarr "revisions" j)

let investigate_incident ?token ~url ~probe_query ~known_at ~valid_at ~budget () : walk_report =
  let http_calls = ref 0 and steps = ref [] and step_n = ref 0 in
  let log op target detail =
    incr step_n;
    steps := { step = !step_n; op; target; detail } :: !steps
  in
  (* Step 1: Orient via /v1/catalog (zero prior schema knowledge) *)
  let cat_path = Printf.sprintf "/v1/catalog?known_at=%Ld&valid_at=%Ld" known_at valid_at in
  let cat = get_ok ?token ~url ~path:cat_path http_calls in
  let snapshot_hash = jstr "canonical_hash" cat in
  let n_types = List.length (jarr "entity_types" cat) and n_edges = Int64.to_int (jint "edge_count" cat) in
  log "CATALOG" (Printf.sprintf "known=%Ld valid=%Ld" known_at valid_at)
    (Printf.sprintf "discovered %d entity types, %Ld nodes, %d edges" n_types (jint "node_count" cat) n_edges);

  (* Step 2: Entry probe via /v1/index?q=... *)
  let idx_path =
    Printf.sprintf "/v1/index?q=%s&known_at=%Ld&valid_at=%Ld&limit=10"
      (Walk_scenario.url_encode probe_query) known_at valid_at
  in
  let idx = get_ok ?token ~url ~path:idx_path http_calls in
  let seeds = jarr "matches" idx in
  log "INDEX_PROBE" ("q=" ^ probe_query)
    (Printf.sprintf "%d matches (truncated=%b)" (List.length seeds) (jbool "truncated" idx));

  let visited = Hashtbl.create 32 in
  let queued = Hashtbl.create 32 in
  let frontier : (int * node_ref * string) list ref = ref [] in
  let retracted_tbl = Hashtbl.create 8 in
  let found_incident : node_ref option ref = ref None in
  let found_package : node_ref option ref = ref None in
  let found_advisory : node_ref option ref = ref None in
  let found_decisions : (node_ref * string) list ref = ref [] in
  let seen_edges : (node_ref * string * node_ref) list ref = ref [] in
  let previews = Hashtbl.create 32 in

  let push_frontier prio (n : node_ref) reason =
    let k = (n.entity_type, n.key) in
    if not (Hashtbl.mem visited k) && not (Hashtbl.mem queued k) && not (Hashtbl.mem retracted_tbl k) then (
      Hashtbl.replace queued k ();
      frontier := (prio, n, reason) :: !frontier)
  in
  let pop_best () =
    let sorted = List.sort (fun (p1, (n1 : node_ref), _) (p2, (n2 : node_ref), _) ->
      match Int.compare p1 p2 with 0 -> compare (n1.entity_type, n1.key) (n2.entity_type, n2.key) | c -> c) !frontier
    in
    match sorted with
    | [] -> None
    | x :: xs -> frontier := xs; Some x
  in

  List.iter
    (fun m ->
      let n = { entity_type = jstr "entity_type" m; key = jstr "key" m } in
      let prev = jstr "payload_preview" m in
      Hashtbl.replace previews (n.entity_type, n.key) prev;
      let prio = if n.entity_type = "incident" then 0 else if n.entity_type = "service" then 2 else 5 in
      if n.entity_type = "incident" && !found_incident = None then found_incident := Some n;
      push_frontier prio n "seed")
    seeds;

  let expansions = ref 0 in
  let governing_decision_opt () =
    let directly_linked (d : node_ref) =
      List.exists
        (fun (s, ek, t) ->
          s = d
          && ((ek = "mitigates" && Some t = !found_advisory)
             || (ek = "applies_to" && Some t = !found_package)))
        !seen_edges
    in
    let approved =
      List.filter (fun (d, prev) ->
          contains_ci ~hay:prev ~needle:"\"approved\"" && directly_linked d)
        !found_decisions
    in
    (* Prefer a decision that mitigates the advisory over a generic package waiver. *)
    match
      List.find_opt
        (fun (d, _) ->
          List.exists (fun (s, ek, t) -> s = d && ek = "mitigates" && Some t = !found_advisory) !seen_edges)
        approved
    with
    | Some (d, _) -> Some d
    | None -> (match approved with (d, _) :: _ -> Some d | [] -> None)
  in
  let goal_satisfied () =
    Option.is_some !found_advisory && Option.is_some (governing_decision_opt ())
  in

  while !expansions < budget && not (goal_satisfied ()) && !frontier <> [] do
    match pop_best () with
    | None -> ()
    | Some (_, cur, why) ->
        let ck = (cur.entity_type, cur.key) in
        Hashtbl.replace visited ck ();
        incr expansions;
        let g_path =
          Printf.sprintf "/v1/graph?type=%s&key=%s&direction=both&depth=1&known_at=%Ld&valid_at=%Ld"
            (Walk_scenario.url_encode cur.entity_type) (Walk_scenario.url_encode cur.key) known_at valid_at
        in
        let g = get_ok ?token ~url ~path:g_path http_calls in
        let is_found = jbool "found" g in
        let edges = jarr "edges" g in
        let nodes = jarr "nodes" g in
        let obs = jarr "ref_observations" g in
        List.iter
          (fun nj ->
            let nt = jstr "entity_type" nj and nk = jstr "key" nj and np = jstr "payload_preview" nj in
            Hashtbl.replace previews (nt, nk) np;
            if nt = "advisory" && contains_ci ~hay:np ~needle:"critical" then
              found_advisory := Some { entity_type = nt; key = nk };
            if nt = "package" && contains_ci ~hay:np ~needle:"crypto" then
              found_package := Some { entity_type = nt; key = nk };
            if nt = "decision" then
              let nr = { entity_type = nt; key = nk } in
              if not (List.exists (fun (d, _) -> d = nr) !found_decisions) then
                found_decisions := (nr, np) :: !found_decisions)
          nodes;
        (* Detect and prune retracted branches from ref_observations *)
        List.iter
          (fun o ->
            if jstr "status" o = "retracted" then
              let rk = (jstr "target_type" o, jstr "target_key" o) in
              if not (Hashtbl.mem retracted_tbl rk) then (
                Hashtbl.replace retracted_tbl rk ();
                log "PRUNE_RETRACTED" (fst rk ^ ":" ^ snd rk)
                  (Printf.sprintf "cited by %s:%s via %s (lsn=%Ld) -> backtracking"
                     (jstr "source_type" o) (jstr "source_key" o) (jstr "edge_kind" o) (jint "cited_lsn" o))))
          obs;
        log "EXPAND" (cur.entity_type ^ ":" ^ cur.key)
          (Printf.sprintf "via %s | found=%b edges=%d nodes=%d obs=%d" why is_found (List.length edges)
             (List.length nodes) (List.length obs));
        List.iter
          (fun e ->
            let ek = jstr "edge_kind" e in
            let s = { entity_type = jstr "src_type" e; key = jstr "src_key" e } in
            let d = { entity_type = jstr "dst_type" e; key = jstr "dst_key" e } in
            seen_edges := (s, ek, d) :: !seen_edges;
            let nb = if s = cur then d else s in
            let prev = Option.value (Hashtbl.find_opt previews (nb.entity_type, nb.key)) ~default:"" in
            let prio = edge_priority ~edge_kind:ek ~neighbor_type:nb.entity_type ~preview:prev in
            push_frontier prio nb ek)
          edges
  done;

  let retracted_leads =
    Hashtbl.fold (fun (t, k) () acc -> { entity_type = t; key = k } :: acc) retracted_tbl []
    |> List.sort compare
  in
  let remaining_frontier = List.map (fun (_, n, _) -> n) !frontier in
  let verdict =
    match !found_advisory with
    | Some adv ->
        (* Hydrate verified witness chain via /v1/entity + /v1/history?known_at= *)
        let w_rev = ref [] in
        let add role nr =
          let item = hydrate_node ?token ~url ~known_at ~valid_at http_calls role nr in
          log "HYDRATE" (nr.entity_type ^ ":" ^ nr.key) (Printf.sprintf "role=%s rev=%Ld lsn=%Ld" role item.rev item.lsn);
          w_rev := item :: !w_rev
        in
        Option.iter (add "trigger_incident") !found_incident;
        Option.iter (add "affected_package") !found_package;
        add "critical_advisory" adv;
        let approved_dec = governing_decision_opt () in
        (match approved_dec with
        | Some dec ->
            let revs = check_history ?token ~url ~known_at http_calls dec in
            log "HISTORY" (dec.entity_type ^ ":" ^ dec.key) (Printf.sprintf "%d revision(s) <= known_at=%Ld" revs known_at);
            add "governing_decision" dec
        | None -> ());
        let witness = List.rev !w_rev in
        let dec_label = match approved_dec with Some d -> d.key | None -> "none (unmitigated)" in
        Complete
          {
            summary = Printf.sprintf "Critical advisory %s found; governing decision: %s" adv.key dec_label;
            witness;
            retracted_leads;
          }
    | None ->
        if remaining_frontier <> [] then
          Incomplete
            {
              reason = Printf.sprintf "expansion budget (%d) exhausted with %d frontier nodes left" budget (List.length remaining_frontier);
              remaining_frontier;
              retracted_leads;
            }
        else
          let dec_note =
            match List.find_opt (fun (_, p) -> contains_ci ~hay:p ~needle:"\"approved\"") !found_decisions with
            | Some (d, _) -> Printf.sprintf " (current governing waiver: %s)" d.key
            | None -> ""
          in
          Absent_in_scope
            {
              closed_scope = Printf.sprintf "0 critical advisories reachable from '%s' at known=%Ld valid=%Ld%s"
                probe_query known_at valid_at dec_note;
              retracted_leads;
            }
  in
  {
    question = Printf.sprintf "Investigate '%s': find critical advisory and governing decision" probe_query;
    known_at; valid_at; snapshot_hash; budget;
    expansions_used = !expansions; http_calls = !http_calls;
    steps = List.rev !steps; verdict;
  }

let print_report (r : walk_report) =
  Printf.printf "=== Iterated Walk: %s ===\n" r.question;
  Printf.printf "Context: known_at=%Ld valid_at=%Ld hash=%s budget=%d expansions=%d http_calls=%d\n"
    r.known_at r.valid_at (String.sub r.snapshot_hash 0 (min 12 (String.length r.snapshot_hash)))
    r.budget r.expansions_used r.http_calls;
  List.iter (fun s -> Printf.printf "  [%02d] %-15s %-28s %s\n" s.step s.op s.target s.detail) r.steps;
  match r.verdict with
  | Complete { summary; witness; retracted_leads } ->
      Printf.printf "VERDICT: COMPLETE -- %s\n" summary;
      List.iter (fun w -> Printf.printf "  witness %-20s %s:%s (rev=%Ld lsn=%Ld)\n" w.role w.entity_type w.key w.rev w.lsn) witness;
      if retracted_leads <> [] then
        Printf.printf "  pruned retracted: %s\n%!"
          (String.concat ", " (List.map (fun (n : node_ref) -> n.entity_type ^ ":" ^ n.key) retracted_leads))
  | Incomplete { reason; remaining_frontier; _ } ->
      Printf.printf "VERDICT: INCOMPLETE -- %s (frontier: %s)\n%!" reason
        (String.concat ", " (List.map (fun (n : node_ref) -> n.entity_type ^ ":" ^ n.key) remaining_frontier))
  | Absent_in_scope { closed_scope; _ } ->
      Printf.printf "VERDICT: ABSENT_IN_SCOPE -- %s\n%!" closed_scope
