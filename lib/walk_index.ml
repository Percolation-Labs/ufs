(* Precomputed immutable walk index over one Reconstruct.snapshot with optional
   copy-on-write delta overlays (Walk_delta + Walk_text_index.with_overlay). *)

type node_id = string * string * string

type t = {
  mutable snap : Reconstruct.snapshot; mutable snap_lazy : (unit -> Reconstruct.snapshot) option;
  rows_arr : Reconstruct.rel_row array; row_idx_tbl : (node_id, int) Hashtbl.t;
  rows_by_type : (string, Reconstruct.rel_row list) Hashtbl.t;
  out_adj_arr : Reconstruct.graph_edge list array; in_adj_arr : Reconstruct.graph_edge list array;
  out_deg_arr : int array; in_deg_arr : int array;
  in_adj_ext : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  obs_by_node : (node_id, (int * Reconstruct.ref_observation) list) Hashtbl.t;
  delta : Walk_delta.t option; mutable catalog_cache : Graph_walk.catalog option;
  mutable text_index_cache : Walk_text_index.t option;
  field_cache : (string, (string, int array) Hashtbl.t) Hashtbl.t; mu : Mutex.t;
}

let preview_max = 180
let make_preview s = if String.length s <= preview_max then s else String.sub s 0 preview_max ^ "..."
let push_list tbl k v = Hashtbl.replace tbl k (v :: Option.value (Hashtbl.find_opt tbl k) ~default:[])

let build_obs_table (snap : Reconstruct.snapshot) =
  let obs_by_node = Hashtbl.create (max 16 (List.length snap.ref_observations * 2)) in
  List.iteri (fun idx (o : Reconstruct.ref_observation) ->
      let s = (o.source_stream, o.source_type, o.source_key) and d = (o.target_stream, o.target_type, o.target_key) in
      push_list obs_by_node s (idx, o); if d <> s then push_list obs_by_node d (idx, o)) snap.ref_observations;
  obs_by_node

let create (snap : Reconstruct.snapshot) : t =
  let rows_arr = Array.of_list snap.rows in
  let n = Array.length rows_arr in
  let row_idx_tbl = Hashtbl.create (max 16 n) and rows_by_type = Hashtbl.create 16 in
  for i = 0 to n - 1 do
    let r = Array.unsafe_get rows_arr i in
    Hashtbl.replace row_idx_tbl (r.stream, r.entity_type, r.key) i; push_list rows_by_type r.entity_type r
  done;
  Hashtbl.filter_map_inplace (fun _ rs -> Some (List.rev rs)) rows_by_type;
  let out_adj_arr = Array.make n [] and in_adj_arr = Array.make n [] in
  let out_deg_arr = Array.make n 0 and in_deg_arr = Array.make n 0 and in_adj_ext = Hashtbl.create 16 in
  List.iter (fun (e : Reconstruct.graph_edge) ->
      (match Hashtbl.find_opt row_idx_tbl (e.src_stream, e.src_type, e.src_key) with
      | Some sid -> Array.unsafe_set out_adj_arr sid (e :: Array.unsafe_get out_adj_arr sid); Array.unsafe_set out_deg_arr sid (Array.unsafe_get out_deg_arr sid + 1)
      | None -> ());
      let d = (e.dst_stream, e.dst_type, e.dst_key) in
      match Hashtbl.find_opt row_idx_tbl d with
      | Some did -> Array.unsafe_set in_adj_arr did (e :: Array.unsafe_get in_adj_arr did); Array.unsafe_set in_deg_arr did (Array.unsafe_get in_deg_arr did + 1)
      | None -> push_list in_adj_ext d e) snap.edges;
  for i = 0 to n - 1 do
    if Array.unsafe_get out_deg_arr i > 1 then Array.unsafe_set out_adj_arr i (List.rev (Array.unsafe_get out_adj_arr i));
    if Array.unsafe_get in_deg_arr i > 1 then Array.unsafe_set in_adj_arr i (List.rev (Array.unsafe_get in_adj_arr i))
  done;
  Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) in_adj_ext;
  { snap; snap_lazy = None; rows_arr; row_idx_tbl; rows_by_type; out_adj_arr; in_adj_arr; out_deg_arr; in_deg_arr;
    in_adj_ext; obs_by_node = build_obs_table snap; delta = None; catalog_cache = None; text_index_cache = None;
    field_cache = Hashtbl.create 8; mu = Mutex.create () }

let base_find_row t id = match Hashtbl.find_opt t.row_idx_tbl id with Some i -> Some (Array.unsafe_get t.rows_arr i) | None -> None
let base_out t id = match Hashtbl.find_opt t.row_idx_tbl id with Some i -> Array.unsafe_get t.out_adj_arr i | None -> []
let base_in t id = match Hashtbl.find_opt t.row_idx_tbl id with Some i -> Array.unsafe_get t.in_adj_arr i | None -> Option.value (Hashtbl.find_opt t.in_adj_ext id) ~default:[]
let base_out_deg t id = match Hashtbl.find_opt t.row_idx_tbl id with Some i -> Array.unsafe_get t.out_deg_arr i | None -> 0
let base_in_deg t id = match Hashtbl.find_opt t.row_idx_tbl id with Some i -> Array.unsafe_get t.in_deg_arr i | None -> List.length (Option.value (Hashtbl.find_opt t.in_adj_ext id) ~default:[])

let lookup_row t id = match t.delta with Some d -> (match Hashtbl.find_opt d.row_ov id with Some opt -> opt | None -> base_find_row t id) | None -> base_find_row t id
let lookup_out t id = match t.delta with Some d -> (match Hashtbl.find_opt d.out_adj_ov id with Some es -> es | None -> base_out t id) | None -> base_out t id
let lookup_in t id = match t.delta with Some d -> (match Hashtbl.find_opt d.in_adj_ov id with Some es -> es | None -> base_in t id) | None -> base_in t id
let lookup_out_deg t id = match t.delta with Some d -> (match Hashtbl.find_opt d.out_deg_ov id with Some n -> n | None -> base_out_deg t id) | None -> base_out_deg t id
let lookup_in_deg t id = match t.delta with Some d -> (match Hashtbl.find_opt d.in_deg_ov id with Some n -> n | None -> base_in_deg t id) | None -> base_in_deg t id

let overlay_parts row_idx_tbl (d : Walk_delta.t) =
  let sup = ref [] and live = ref [] in
  Hashtbl.iter (fun id opt ->
      (match Hashtbl.find_opt row_idx_tbl id with Some rid -> sup := rid :: !sup | None -> ());
      match opt with Some r -> live := r :: !live | None -> ()) d.row_ov;
  let extra = Array.of_list !live in
  Array.sort (fun (a : Reconstruct.rel_row) b ->
      match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c) extra;
  (!sup, extra)

let advance_delta base ~known_at ~materialize_snap ~delta_frames =
  let n_base = Array.length base.rows_arr in
  let prev_ov = match base.delta with None -> 0 | Some d -> Hashtbl.length d.row_ov in
  if n_base < 1024 || prev_ov + List.length delta_frames > max 4096 (n_base / 20) then None
  else
    match
      Walk_delta.build
        ~base_find_row:(base_find_row base)
        ~base_out_adj:(base_out base)
        ~base_in_adj:(base_in base)
        ~prev_delta:base.delta ~stream:base.snap.Reconstruct.stream ~delta_frames
    with
    | None -> None
    | Some (delta, _, _) ->
        let next_text =
          match base.text_index_cache with
          | None -> None
          | Some base_ti ->
              let superseded, extra_rows = overlay_parts base.row_idx_tbl delta in
              Some (Walk_text_index.with_overlay base_ti ~superseded ~extra_rows)
        in
        let shallow_snap = { base.snap with known_at } in
        Some { base with snap = shallow_snap; snap_lazy = Some materialize_snap; delta = Some delta;
               catalog_cache = None; text_index_cache = next_text }

let snapshot t =
  match t.snap_lazy with
  | None -> t.snap
  | Some _ ->
      Mutex.lock t.mu;
      Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () ->
          match t.snap_lazy with
          | None -> t.snap
          | Some fn -> let s = fn () in t.snap <- s; t.snap_lazy <- None; s)
let find_row t ~entity_type ~key = lookup_row t (t.snap.stream, entity_type, key)
let row_index_of t ~entity_type ~key = Hashtbl.find_opt t.row_idx_tbl (t.snap.stream, entity_type, key)

let rows_of_type t et =
  match t.delta with
  | Some d when Hashtbl.mem d.touched_types et ->
      let base_rs = Option.value (Hashtbl.find_opt t.rows_by_type et) ~default:[] in
      let kept = List.filter (fun (r : Reconstruct.rel_row) -> not (Hashtbl.mem d.row_ov (r.stream, r.entity_type, r.key))) base_rs in
      let added = Hashtbl.fold (fun (_, t', _) opt acc -> if t' = et then match opt with Some r -> r :: acc | None -> acc else acc) d.row_ov [] in
      List.sort (fun (a : Reconstruct.rel_row) b -> String.compare a.key b.key) (kept @ added)
  | _ -> Option.value (Hashtbl.find_opt t.rows_by_type et) ~default:[]

let text_index t =
  match t.text_index_cache with
  | Some ti -> ti
  | None ->
      Mutex.lock t.mu;
      Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () ->
          match t.text_index_cache with
          | Some ti -> ti
          | None ->
              let base_ti = Walk_text_index.create t.rows_arr in
              let ti =
                match t.delta with
                | None -> base_ti
                | Some d ->
                    let superseded, extra_rows = overlay_parts t.row_idx_tbl d in
                    Walk_text_index.with_overlay base_ti ~superseded ~extra_rows
              in
              t.text_index_cache <- Some ti; ti)

let catalog t =
  Mutex.lock t.mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () ->
      match t.catalog_cache with
      | Some c -> c
      | None ->
          let s = match t.snap_lazy with None -> t.snap | Some fn -> let s = fn () in t.snap <- s; t.snap_lazy <- None; s in
          let c = Graph_walk.catalog s in t.catalog_cache <- Some c; c)

let summarize_row t ~include_payload (r : Reconstruct.rel_row) : Graph_walk.node_summary =
  let id = (r.stream, r.entity_type, r.key) in
  { stream = r.stream; entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn;
    valid_from_ms = r.valid_from_ms; valid_to_ms = r.valid_to_ms; schema = r.schema; author = r.author;
    out_degree = lookup_out_deg t id; in_degree = lookup_in_deg t id;
    payload_preview = make_preview r.payload; payload = if include_payload then Some r.payload else None }

let summarize_rows ?(include_payload = false) t rows = List.map (summarize_row t ~include_payload) rows

let ascii_lower c = if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c

let contains_ci ~hay ~needle =
  let hlen = String.length hay and nlen = String.length needle in
  if nlen = 0 then true else if nlen > hlen then false
  else let n0 = String.unsafe_get needle 0 and last = hlen - nlen in
       let rec m i j = j = nlen || (ascii_lower (String.unsafe_get hay (i + j)) = String.unsafe_get needle j && m i (j + 1)) in
       let rec loop i = i <= last && ((ascii_lower (String.unsafe_get hay i) = n0 && m i 1) || loop (i + 1)) in loop 0

let query_tokens q =
  String.lowercase_ascii q |> String.split_on_char ' ' |> List.filter_map (fun s -> let tr = String.trim s in if tr = "" then None else Some tr)

let row_matches_field ~field ~value (r : Reconstruct.rel_row) =
  match field with
  | "entity_type" -> r.entity_type = value | "key" -> r.key = value | "author" -> r.author = value | "schema" -> r.schema = value
  | "kind" -> (match r.kind with Frame.Live -> value = "live" | Frame.Tombstone -> value = "tombstone" | Frame.Retract _ -> value = "retract" | Frame.Omitted _ -> value = "omitted")
  | _ ->
      let flc = String.lowercase_ascii field and vlc = String.lowercase_ascii value in
      contains_ci ~hay:r.payload ~needle:flc && contains_ci ~hay:r.payload ~needle:vlc
      && List.exists (fun (k, v) -> k = field && v = value) (Secondary_index.extract_payload_fields r.payload)

let row_matches_tokens tokens (r : Reconstruct.rel_row) =
  match tokens with [] -> true
  | _ -> List.for_all (fun needle -> contains_ci ~hay:r.payload ~needle || contains_ci ~hay:r.key ~needle || contains_ci ~hay:r.entity_type ~needle || contains_ci ~hay:r.author ~needle || contains_ci ~hay:r.schema ~needle) tokens

let field_index t field =
  Mutex.lock t.mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () ->
      match Hashtbl.find_opt t.field_cache field with
      | Some idx -> idx
      | None ->
          let idx = Walk_text_index.extract_field_index t.rows_arr ~field in
          if Hashtbl.length t.field_cache < 8 then Hashtbl.replace t.field_cache field idx; idx)

let iter_merged (rows_arr : Reconstruct.rel_row array) (bids : int array) (exs : Reconstruct.rel_row array) ~f_base ~f_extra =
  let nb = Array.length bids and ne = Array.length exs and i = ref 0 and j = ref 0 in
  while !i < nb && !j < ne do
    let rb = Array.unsafe_get rows_arr (Array.unsafe_get bids !i) and re = Array.unsafe_get exs !j in
    let c = match String.compare rb.entity_type re.entity_type with 0 -> String.compare rb.key re.key | x -> x in
    if c <= 0 then (f_base rb; incr i) else (f_extra re; incr j)
  done;
  while !i < nb do f_base (Array.unsafe_get rows_arr (Array.unsafe_get bids !i)); incr i done;
  while !j < ne do f_extra (Array.unsafe_get exs !j); incr j done

let search ?entity_type ?field ?value ?query ?(limit = 50) ?(include_payload = false) t : Graph_walk.search_result =
  let tokens = match query with None -> [] | Some q -> query_tokens q in
  let total = ref 0 and acc = ref [] and count = ref 0 and lim = max 0 limit in
  let check_row ~skip_field (r : Reconstruct.rel_row) =
    let ok_t = match entity_type with None -> true | Some et -> r.entity_type = et in
    let ok_f = if skip_field then true else match (field, value) with Some f, Some v -> row_matches_field ~field:f ~value:v r | _ -> true in
    if ok_t && ok_f && row_matches_tokens tokens r then (incr total; if !count < lim then (incr count; acc := summarize_row t ~include_payload r :: !acc))
  in
  let delta_extra =
    match t.delta with
    | None -> [||]
    | Some d -> snd (overlay_parts t.row_idx_tbl d)
  in
  let is_superseded (r : Reconstruct.rel_row) =
    match t.delta with None -> false | Some d -> Hashtbl.mem d.row_ov (r.stream, r.entity_type, r.key)
  in
  let field_ids =
    match (field, value) with
    | Some f, Some v when Array.length t.rows_arr >= 256 && f <> "entity_type" && f <> "key" && f <> "author" && f <> "schema" && f <> "kind" ->
        Some (Option.value (Hashtbl.find_opt (field_index t f) v) ~default:[||])
    | _ -> None
  in
  let kw_res =
    match (tokens, field_ids) with
    | [], _ -> None
    | _, Some fids when Array.length fids <= 1024 -> None
    | _ when Array.length t.rows_arr >= 256 -> Walk_text_index.keyword_candidates (text_index t) ~tokens
    | _ -> None
  in
  let run_field fids =
    iter_merged t.rows_arr fids delta_extra
      ~f_base:(fun r -> if not (is_superseded r) then check_row ~skip_field:true r)
      ~f_extra:(check_row ~skip_field:false)
  in
  let run_kw (bids, exs) =
    iter_merged t.rows_arr bids exs ~f_base:(check_row ~skip_field:false) ~f_extra:(check_row ~skip_field:false)
  in
  (match (field_ids, kw_res) with
  | Some fids, None -> run_field fids
  | None, Some kw -> run_kw kw
  | Some fids, Some ((bids, exs) as kw) ->
      if Array.length fids + Array.length delta_extra <= Array.length bids + Array.length exs then run_field fids else run_kw kw
  | None, None ->
      (match entity_type with
      | Some et -> List.iter (check_row ~skip_field:false) (rows_of_type t et)
      | None ->
          let base_ids = Array.init (Array.length t.rows_arr) Fun.id in
          iter_merged t.rows_arr base_ids delta_extra
            ~f_base:(fun r -> if not (is_superseded r) then check_row ~skip_field:false r)
            ~f_extra:(check_row ~skip_field:false)));
  { total_matches = !total; truncated = !total > !count; matches = List.rev !acc }

let edge_key (e : Reconstruct.graph_edge) = (e.src_stream, e.src_type, e.src_key, e.edge_kind, e.dst_stream, e.dst_type, e.dst_key, e.dst_rev)

let expand ?(direction = Graph_walk.Out) ?(edge_kinds = []) ?limit ?(include_payload = false) t ~start_type ~start_key ~max_depth : Graph_walk.expand_result =
  let s_id = (t.snap.stream, start_type, start_key) in
  let seed_row = lookup_row t s_id in
  let found = Option.is_some seed_row and seed = Option.map (summarize_row t ~include_payload) seed_row in
  let allow_kind (e : Reconstruct.graph_edge) = edge_kinds = [] || List.mem e.edge_kind edge_kinds in
  let visited = Hashtbl.create 16 and touched = Hashtbl.create 16 and seen_edges = Hashtbl.create 32 and queue = Queue.create () in
  if found || lookup_out t s_id <> [] || lookup_in t s_id <> [] then (Hashtbl.replace visited s_id (); Hashtbl.replace touched s_id (); Queue.push (s_id, 0) queue);
  let edges_rev = ref [] and edge_count = ref 0 and truncated = ref false in
  let step_edge (e : Reconstruct.graph_edge) next_node depth =
    if allow_kind e then
      let ek = edge_key e in
      if not (Hashtbl.mem seen_edges ek) then
        match limit with
        | Some lim when !edge_count >= lim -> truncated := true
        | _ ->
            Hashtbl.replace seen_edges ek (); edges_rev := e :: !edges_rev; incr edge_count;
            Hashtbl.replace touched (e.src_stream, e.src_type, e.src_key) (); Hashtbl.replace touched (e.dst_stream, e.dst_type, e.dst_key) ();
            if not (Hashtbl.mem visited next_node) then (Hashtbl.replace visited next_node (); Queue.push (next_node, depth + 1) queue)
  in
  while max_depth > 0 && not (Queue.is_empty queue) do
    let node, depth = Queue.pop queue in
    if depth < max_depth then (
      if direction = Graph_walk.Out || direction = Graph_walk.Both then List.iter (fun e -> step_edge e (e.dst_stream, e.dst_type, e.dst_key) depth) (lookup_out t node);
      if direction = Graph_walk.In || direction = Graph_walk.Both then List.iter (fun e -> step_edge e (e.src_stream, e.src_type, e.src_key) depth) (lookup_in t node))
  done;
  let nodes =
    Hashtbl.fold (fun id () acc -> match lookup_row t id with Some r -> summarize_row t ~include_payload r :: acc | None -> acc) touched []
    |> List.sort (fun (a : Graph_walk.node_summary) b -> match String.compare a.stream b.stream with 0 -> (match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c) | c -> c)
  in
  let ref_observations =
    match t.delta with
    | None ->
        let seen_obs = Hashtbl.create 16 in
        let add_obs id = List.iter (fun (idx, o) -> Hashtbl.replace seen_obs idx o) (Option.value (Hashtbl.find_opt t.obs_by_node id) ~default:[]) in
        Hashtbl.iter (fun id () -> add_obs id) touched; add_obs s_id;
        Hashtbl.fold (fun idx o acc -> (idx, o) :: acc) seen_obs [] |> List.sort (fun (i1, _) (i2, _) -> Int.compare i1 i2) |> List.map snd
    | Some _ -> Walk_delta.observe_touched ~lookup_row:(lookup_row t) ~lookup_out:(lookup_out t) touched
  in
  { found; seed; direction; max_depth; edge_kinds; truncated = !truncated; nodes; edges = List.rev !edges_rev; ref_observations }
