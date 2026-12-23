(* Precomputed immutable walk index over one Reconstruct.snapshot.
   Eliminates per-request O(N+E) adjacency, degree, observation, and catalog
   rebuilds across multi-turn agent walks. *)

type node_id = string * string * string

type t = {
  snap : Reconstruct.snapshot;
  row_tbl : (node_id, Reconstruct.rel_row) Hashtbl.t;
  out_adj : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  in_adj : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  out_deg : (node_id, int) Hashtbl.t;
  in_deg : (node_id, int) Hashtbl.t;
  obs_by_node : (node_id, (int * Reconstruct.ref_observation) list) Hashtbl.t;
  mutable catalog_cache : Graph_walk.catalog option;
  mu : Mutex.t;
}

let preview_max = 180
let make_preview s = if String.length s <= preview_max then s else String.sub s 0 preview_max ^ "..."

let bump tbl k =
  Hashtbl.replace tbl k (1 + Option.value (Hashtbl.find_opt tbl k) ~default:0)

let push_list tbl k v =
  Hashtbl.replace tbl k (v :: Option.value (Hashtbl.find_opt tbl k) ~default:[])

let create (snap : Reconstruct.snapshot) : t =
  let n_rows = max 16 (List.length snap.rows) in
  let row_tbl = Hashtbl.create n_rows in
  List.iter (fun (r : Reconstruct.rel_row) -> Hashtbl.replace row_tbl (r.stream, r.entity_type, r.key) r)
    snap.rows;
  let out_adj = Hashtbl.create n_rows and in_adj = Hashtbl.create n_rows in
  let out_deg = Hashtbl.create n_rows and in_deg = Hashtbl.create n_rows in
  List.iter
    (fun (e : Reconstruct.graph_edge) ->
      let s = (e.src_stream, e.src_type, e.src_key) and d = (e.dst_stream, e.dst_type, e.dst_key) in
      push_list out_adj s e;
      push_list in_adj d e;
      bump out_deg s;
      bump in_deg d)
    snap.edges;
  Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) out_adj;
  Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) in_adj;
  let obs_by_node = Hashtbl.create (max 16 (List.length snap.ref_observations * 2)) in
  List.iteri
    (fun idx (o : Reconstruct.ref_observation) ->
      let s = (o.source_stream, o.source_type, o.source_key) in
      let d = (o.target_stream, o.target_type, o.target_key) in
      push_list obs_by_node s (idx, o);
      if d <> s then push_list obs_by_node d (idx, o))
    snap.ref_observations;
  { snap; row_tbl; out_adj; in_adj; out_deg; in_deg; obs_by_node; catalog_cache = None; mu = Mutex.create () }

let snapshot t = t.snap

let catalog t =
  Mutex.lock t.mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () ->
      match t.catalog_cache with
      | Some c -> c
      | None ->
          let c = Graph_walk.catalog t.snap in
          t.catalog_cache <- Some c;
          c)

let summarize_row t ~include_payload (r : Reconstruct.rel_row) : Graph_walk.node_summary =
  let id = (r.stream, r.entity_type, r.key) in
  {
    stream = r.stream; entity_type = r.entity_type; key = r.key;
    rev = r.rev; lsn = r.lsn; valid_from_ms = r.valid_from_ms; valid_to_ms = r.valid_to_ms;
    schema = r.schema; author = r.author;
    out_degree = Option.value (Hashtbl.find_opt t.out_deg id) ~default:0;
    in_degree = Option.value (Hashtbl.find_opt t.in_deg id) ~default:0;
    payload_preview = make_preview r.payload;
    payload = if include_payload then Some r.payload else None;
  }

let summarize_rows ?(include_payload = false) t rows =
  List.map (summarize_row t ~include_payload) rows

let contains_substring ~hay ~needle =
  let hlen = String.length hay and nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub hay i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let query_tokens q =
  String.lowercase_ascii q |> String.split_on_char ' '
  |> List.filter_map (fun s -> let tr = String.trim s in if tr = "" then None else Some tr)

let row_matches_field ~field ~value (r : Reconstruct.rel_row) =
  match field with
  | "entity_type" -> r.entity_type = value
  | "key" -> r.key = value
  | "author" -> r.author = value
  | "schema" -> r.schema = value
  | "kind" -> (
      match r.kind with
      | Frame.Live -> value = "live" | Frame.Tombstone -> value = "tombstone"
      | Frame.Retract _ -> value = "retract" | Frame.Omitted _ -> value = "omitted")
  | _ ->
      List.exists (fun (k, v) -> k = field && v = value)
        (Secondary_index.extract_payload_fields r.payload)

let row_matches_tokens tokens (r : Reconstruct.rel_row) =
  match tokens with
  | [] -> true
  | _ ->
      let hay =
        String.lowercase_ascii
          (r.entity_type ^ " " ^ r.key ^ " " ^ r.author ^ " " ^ r.schema ^ " " ^ r.payload)
      in
      List.for_all (fun needle -> contains_substring ~hay ~needle) tokens

let search ?entity_type ?field ?value ?query ?(limit = 50) ?(include_payload = false) t :
    Graph_walk.search_result =
  let tokens = match query with None -> [] | Some q -> query_tokens q in
  let total = ref 0 and acc = ref [] and count = ref 0 in
  let lim = max 0 limit in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      let ok_type = match entity_type with None -> true | Some et -> r.entity_type = et in
      let ok_field =
        match (field, value) with
        | Some f, Some v -> row_matches_field ~field:f ~value:v r
        | _ -> true
      in
      if ok_type && ok_field && row_matches_tokens tokens r then (
        incr total;
        if !count < lim then (
          incr count;
          acc := summarize_row t ~include_payload r :: !acc)))
    t.snap.rows;
  { total_matches = !total; truncated = !total > !count; matches = List.rev !acc }

let edge_key (e : Reconstruct.graph_edge) =
  (e.src_stream, e.src_type, e.src_key, e.edge_kind, e.dst_stream, e.dst_type, e.dst_key, e.dst_rev)

let expand ?(direction = Graph_walk.Out) ?(edge_kinds = []) ?limit ?(include_payload = false) t
    ~start_type ~start_key ~max_depth : Graph_walk.expand_result =
  let s_id = (t.snap.stream, start_type, start_key) in
  let seed_row = Hashtbl.find_opt t.row_tbl s_id in
  let found = Option.is_some seed_row in
  let seed = Option.map (summarize_row t ~include_payload) seed_row in
  let allow_kind (e : Reconstruct.graph_edge) = edge_kinds = [] || List.mem e.edge_kind edge_kinds in
  let visited = Hashtbl.create 16 and touched = Hashtbl.create 16 and seen_edges = Hashtbl.create 32 in
  let queue = Queue.create () in
  let has_seed =
    found || Hashtbl.mem t.out_adj s_id || Hashtbl.mem t.in_adj s_id
  in
  if has_seed then (
    Hashtbl.replace visited s_id ();
    Hashtbl.replace touched s_id ();
    Queue.push (s_id, 0) queue);
  let edges_rev = ref [] and edge_count = ref 0 and truncated = ref false in
  let step_edge (e : Reconstruct.graph_edge) next_node depth =
    if allow_kind e then
      let ek = edge_key e in
      if not (Hashtbl.mem seen_edges ek) then
        match limit with
        | Some lim when !edge_count >= lim -> truncated := true
        | _ ->
            Hashtbl.replace seen_edges ek ();
            edges_rev := e :: !edges_rev;
            incr edge_count;
            Hashtbl.replace touched (e.src_stream, e.src_type, e.src_key) ();
            Hashtbl.replace touched (e.dst_stream, e.dst_type, e.dst_key) ();
            if not (Hashtbl.mem visited next_node) then (
              Hashtbl.replace visited next_node ();
              Queue.push (next_node, depth + 1) queue)
  in
  while max_depth > 0 && not (Queue.is_empty queue) do
    let node, depth = Queue.pop queue in
    if depth < max_depth then (
      if direction = Graph_walk.Out || direction = Graph_walk.Both then
        List.iter (fun e -> step_edge e (e.dst_stream, e.dst_type, e.dst_key) depth)
          (Option.value (Hashtbl.find_opt t.out_adj node) ~default:[]);
      if direction = Graph_walk.In || direction = Graph_walk.Both then
        List.iter (fun e -> step_edge e (e.src_stream, e.src_type, e.src_key) depth)
          (Option.value (Hashtbl.find_opt t.in_adj node) ~default:[]))
  done;
  let nodes =
    Hashtbl.fold
      (fun id () acc ->
        match Hashtbl.find_opt t.row_tbl id with
        | Some r -> summarize_row t ~include_payload r :: acc
        | None -> acc)
      touched []
    |> List.sort (fun (a : Graph_walk.node_summary) b ->
           match String.compare a.stream b.stream with
           | 0 -> (match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c)
           | c -> c)
  in
  let seen_obs = Hashtbl.create 16 in
  let add_obs_for id =
    List.iter (fun (idx, o) -> Hashtbl.replace seen_obs idx o)
      (Option.value (Hashtbl.find_opt t.obs_by_node id) ~default:[])
  in
  Hashtbl.iter (fun id () -> add_obs_for id) touched;
  add_obs_for s_id;
  let ref_observations =
    Hashtbl.fold (fun idx o acc -> (idx, o) :: acc) seen_obs []
    |> List.sort (fun (i1, _) (i2, _) -> Int.compare i1 i2)
    |> List.map snd
  in
  {
    found; seed; direction; max_depth; edge_kinds; truncated = !truncated;
    nodes; edges = List.rev !edges_rev; ref_observations;
  }
