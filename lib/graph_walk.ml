(* Iterated agent graph-walking primitives: catalog, bitemporal search, and
   bidirectional bounded node expansion over a Reconstruct.snapshot. *)

type direction = Out | In | Both

let direction_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "out" -> Ok Out
  | "in" -> Ok In
  | "both" -> Ok Both
  | other -> Error (Printf.sprintf "invalid direction '%s' (expected 'out', 'in' or 'both')" other)

let direction_to_string = function Out -> "out" | In -> "in" | Both -> "both"

type type_summary = { entity_type : string; count : int; fields : string list }
type edge_triple_summary = { src_type : string; edge_kind : string; dst_type : string; count : int }

type catalog = {
  lineage : string; stream : string; projector_version : string;
  known_at : int64; valid_at : int64; canonical_hash : string;
  node_count : int; edge_count : int;
  entity_types : type_summary list; edge_kinds : edge_triple_summary list;
}

type node_summary = {
  stream : string; entity_type : string; key : string;
  rev : int64; lsn : int64; valid_from_ms : int64; valid_to_ms : int64 option;
  schema : string; author : string; out_degree : int; in_degree : int;
  payload_preview : string; payload : string option;
}

type search_result = { total_matches : int; truncated : bool; matches : node_summary list }

type expand_result = {
  found : bool; seed : node_summary option; direction : direction;
  max_depth : int; edge_kinds : string list; truncated : bool;
  nodes : node_summary list; edges : Reconstruct.graph_edge list;
  ref_observations : Reconstruct.ref_observation list;
}

let preview_max = 180
let make_preview s = if String.length s <= preview_max then s else String.sub s 0 preview_max ^ "..."

let bump tbl k =
  Hashtbl.replace tbl k (1 + Option.value (Hashtbl.find_opt tbl k) ~default:0)

let degree_tables (snap : Reconstruct.snapshot) =
  let out_deg = Hashtbl.create 64 and in_deg = Hashtbl.create 64 in
  List.iter
    (fun (e : Reconstruct.graph_edge) ->
      bump out_deg (e.src_stream, e.src_type, e.src_key);
      bump in_deg (e.dst_stream, e.dst_type, e.dst_key))
    snap.edges;
  (out_deg, in_deg)

let summarize_row ~out_deg ~in_deg ~include_payload (r : Reconstruct.rel_row) =
  let id = (r.stream, r.entity_type, r.key) in
  {
    stream = r.stream; entity_type = r.entity_type; key = r.key;
    rev = r.rev; lsn = r.lsn; valid_from_ms = r.valid_from_ms; valid_to_ms = r.valid_to_ms;
    schema = r.schema; author = r.author;
    out_degree = Option.value (Hashtbl.find_opt out_deg id) ~default:0;
    in_degree = Option.value (Hashtbl.find_opt in_deg id) ~default:0;
    payload_preview = make_preview r.payload;
    payload = if include_payload then Some r.payload else None;
  }

let summarize_rows ?(include_payload = false) (snap : Reconstruct.snapshot) rows =
  let out_deg, in_deg = degree_tables snap in
  List.map (summarize_row ~out_deg ~in_deg ~include_payload) rows

let catalog (snap : Reconstruct.snapshot) : catalog =
  let type_counts = Hashtbl.create 16 and type_fields = Hashtbl.create 16 in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      bump type_counts r.entity_type;
      let fset =
        match Hashtbl.find_opt type_fields r.entity_type with
        | Some s -> s
        | None -> let s = Hashtbl.create 12 in Hashtbl.replace type_fields r.entity_type s; s
      in
      List.iter (fun (k, _) -> Hashtbl.replace fset k ())
        (Secondary_index.extract_payload_fields r.payload))
    snap.rows;
  let entity_types =
    Hashtbl.fold
      (fun entity_type count acc ->
        let fields =
          match Hashtbl.find_opt type_fields entity_type with
          | None -> []
          | Some fset -> Hashtbl.fold (fun f () fs -> f :: fs) fset [] |> List.sort String.compare
        in
        { entity_type; count; fields } :: acc)
      type_counts []
    |> List.sort (fun (a : type_summary) b -> String.compare a.entity_type b.entity_type)
  in
  let triple_counts = Hashtbl.create 16 in
  List.iter (fun (e : Reconstruct.graph_edge) -> bump triple_counts (e.src_type, e.edge_kind, e.dst_type))
    snap.edges;
  let edge_kinds =
    Hashtbl.fold
      (fun (src_type, edge_kind, dst_type) count acc -> { src_type; edge_kind; dst_type; count } :: acc)
      triple_counts []
    |> List.sort (fun a b ->
           match String.compare a.edge_kind b.edge_kind with
           | 0 -> (match String.compare a.src_type b.src_type with 0 -> String.compare a.dst_type b.dst_type | c -> c)
           | c -> c)
  in
  {
    lineage = snap.lineage; stream = snap.stream; projector_version = snap.projector_version;
    known_at = snap.known_at; valid_at = snap.valid_at; canonical_hash = snap.canonical_hash;
    node_count = List.length snap.rows; edge_count = List.length snap.edges;
    entity_types; edge_kinds;
  }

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
  |> List.filter_map (fun s -> let t = String.trim s in if t = "" then None else Some t)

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

let rec take n acc = function
  | _ when n <= 0 -> List.rev acc
  | [] -> List.rev acc
  | x :: xs -> take (n - 1) (x :: acc) xs

let search ?entity_type ?field ?value ?query ?(limit = 50) ?(include_payload = false)
    (snap : Reconstruct.snapshot) : search_result =
  let tokens = match query with None -> [] | Some q -> query_tokens q in
  let matching =
    List.filter
      (fun (r : Reconstruct.rel_row) ->
        let ok_type = match entity_type with None -> true | Some t -> r.entity_type = t in
        let ok_field =
          match (field, value) with
          | Some f, Some v -> row_matches_field ~field:f ~value:v r
          | _ -> true
        in
        ok_type && ok_field && row_matches_tokens tokens r)
      snap.rows
  in
  let total_matches = List.length matching in
  let capped = if limit <= 0 then [] else take limit [] matching in
  let out_deg, in_deg = degree_tables snap in
  let matches = List.map (summarize_row ~out_deg ~in_deg ~include_payload) capped in
  { total_matches; truncated = total_matches > List.length capped; matches }

let edge_key (e : Reconstruct.graph_edge) =
  (e.src_stream, e.src_type, e.src_key, e.edge_kind, e.dst_stream, e.dst_type, e.dst_key, e.dst_rev)

let expand ?(direction = Out) ?(edge_kinds = []) ?limit ?(include_payload = false)
    (snap : Reconstruct.snapshot) ~start_type ~start_key ~max_depth : expand_result =
  let out_deg, in_deg = degree_tables snap in
  let row_tbl = Hashtbl.create (max 16 (List.length snap.rows)) in
  List.iter (fun (r : Reconstruct.rel_row) -> Hashtbl.replace row_tbl (r.stream, r.entity_type, r.key) r)
    snap.rows;
  let seed_row = Reconstruct.find_row ~entity_type:start_type ~key:start_key snap in
  let found = Option.is_some seed_row in
  let seed = Option.map (summarize_row ~out_deg ~in_deg ~include_payload) seed_row in
  let allow_kind (e : Reconstruct.graph_edge) = edge_kinds = [] || List.mem e.edge_kind edge_kinds in
  let out_adj = Hashtbl.create 32 and in_adj = Hashtbl.create 32 in
  List.iter
    (fun (e : Reconstruct.graph_edge) ->
      if allow_kind e then (
        let s = (e.src_stream, e.src_type, e.src_key) and d = (e.dst_stream, e.dst_type, e.dst_key) in
        Hashtbl.replace out_adj s (e :: Option.value (Hashtbl.find_opt out_adj s) ~default:[]);
        Hashtbl.replace in_adj d (e :: Option.value (Hashtbl.find_opt in_adj d) ~default:[])))
    snap.edges;
  Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) out_adj;
  Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) in_adj;
  let seed_streams =
    let from_rows =
      List.filter_map (fun (r : Reconstruct.rel_row) ->
          if r.entity_type = start_type && r.key = start_key then Some r.stream else None) snap.rows
    and from_edges =
      List.filter_map (fun (e : Reconstruct.graph_edge) ->
          if e.src_type = start_type && e.src_key = start_key then Some e.src_stream
          else if e.dst_type = start_type && e.dst_key = start_key then Some e.dst_stream
          else None) snap.edges
    in
    List.sort_uniq String.compare (from_rows @ from_edges)
  in
  let visited = Hashtbl.create 32 and touched = Hashtbl.create 32 and seen_edges = Hashtbl.create 64 in
  let queue = Queue.create () in
  List.iter
    (fun s ->
      let node = (s, start_type, start_key) in
      if not (Hashtbl.mem visited node) then (
        Hashtbl.replace visited node (); Hashtbl.replace touched node (); Queue.push (node, 0) queue))
    seed_streams;
  let edges_rev = ref [] and edge_count = ref 0 and truncated = ref false in
  let step_edge (e : Reconstruct.graph_edge) next_node depth =
    let ek = edge_key e in
    if not (Hashtbl.mem seen_edges ek) then
      match limit with
      | Some lim when !edge_count >= lim -> truncated := true
      | _ ->
          Hashtbl.replace seen_edges ek (); edges_rev := e :: !edges_rev; incr edge_count;
          Hashtbl.replace touched (e.src_stream, e.src_type, e.src_key) ();
          Hashtbl.replace touched (e.dst_stream, e.dst_type, e.dst_key) ();
          if not (Hashtbl.mem visited next_node) then (
            Hashtbl.replace visited next_node (); Queue.push (next_node, depth + 1) queue)
  in
  while max_depth > 0 && not (Queue.is_empty queue) do
    let node, depth = Queue.pop queue in
    if depth < max_depth then (
      if direction = Out || direction = Both then
        List.iter (fun e -> step_edge e (e.dst_stream, e.dst_type, e.dst_key) depth)
          (Option.value (Hashtbl.find_opt out_adj node) ~default:[]);
      if direction = In || direction = Both then
        List.iter (fun e -> step_edge e (e.src_stream, e.src_type, e.src_key) depth)
          (Option.value (Hashtbl.find_opt in_adj node) ~default:[]))
  done;
  let nodes =
    Hashtbl.fold
      (fun id () acc ->
        match Hashtbl.find_opt row_tbl id with
        | Some r -> summarize_row ~out_deg ~in_deg ~include_payload r :: acc
        | None -> acc)
      touched []
    |> List.sort (fun a b ->
           match String.compare a.stream b.stream with
           | 0 -> (match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c)
           | c -> c)
  in
  let ref_observations =
    List.filter
      (fun (o : Reconstruct.ref_observation) ->
        Hashtbl.mem touched (o.source_stream, o.source_type, o.source_key)
        || Hashtbl.mem touched (o.target_stream, o.target_type, o.target_key)
        || (o.source_type = start_type && o.source_key = start_key)
        || (o.target_type = start_type && o.target_key = start_key))
      snap.ref_observations
  in
  {
    found; seed; direction; max_depth; edge_kinds; truncated = !truncated;
    nodes; edges = List.rev !edges_rev; ref_observations;
  }
