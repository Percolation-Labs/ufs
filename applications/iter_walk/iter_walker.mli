(** Iterated agent graph walker over Recollect HTTP endpoints.

    Implements Percolate's "Queries That Find Their Way" state-transition loop:
      orient (/v1/catalog)
      -> probe (/v1/index?q=... or field=value)
      -> iteratively expand frontier (/v1/graph?direction=both&depth=1)
      -> prune retracted/dead-end branches & backtrack via remaining frontier
      -> hydrate only witness nodes (/v1/entity, /v1/history?known_at=...)
      -> terminate with Complete (witness), Incomplete (budget exhausted), or
         Absent_in_scope (closed search). *)

type node_ref = {
  entity_type : string;
  key : string;
}

type witness_item = {
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  role : string;
  payload : string;
}

type step_trace = {
  step : int;
  op : string;
  target : string;
  detail : string;
}

type verdict =
  | Complete of {
      summary : string;
      witness : witness_item list;
      retracted_leads : node_ref list;
    }
  | Incomplete of {
      reason : string;
      remaining_frontier : node_ref list;
      retracted_leads : node_ref list;
    }
  | Absent_in_scope of {
      closed_scope : string;
      retracted_leads : node_ref list;
    }

type walk_report = {
  question : string;
  known_at : int64;
  valid_at : int64;
  snapshot_hash : string;
  budget : int;
  expansions_used : int;
  http_calls : int;
  steps : step_trace list;
  verdict : verdict;
}

val investigate_incident :
  ?token:string ->
  url:string ->
  probe_query:string ->
  known_at:int64 ->
  valid_at:int64 ->
  budget:int ->
  unit ->
  walk_report
(** Walk from an incident/service keyword probe to find the critical advisory
    (if any) and the currently approved governing decision, pruning retracted
    hypotheses and backtracking via the frontier. *)

val print_report : walk_report -> unit
