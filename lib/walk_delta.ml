(* Immutable copy-on-write delta overlay for Walk_index. *)

type node_id = string * string * string

type t = {
  row_ov : (node_id, Reconstruct.rel_row option) Hashtbl.t;
  out_adj_ov : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  in_adj_ov : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  out_deg_ov : (node_id, int) Hashtbl.t;
  in_deg_ov : (node_id, int) Hashtbl.t;
  touched_types : (string, unit) Hashtbl.t;
}

let edges_of_row (r : Reconstruct.rel_row) : Reconstruct.graph_edge list =
  List.map (fun (e : Frame.ref_edge) ->
      { Reconstruct.src_stream = r.stream; src_type = r.entity_type; src_key = r.key; src_rev = r.rev;
        edge_kind = e.edge_kind; dst_stream = e.target_stream; dst_type = e.target_type;
        dst_key = e.target_key; dst_rev = e.target_rev }) r.refs

let build ~base_find_row ~base_out_adj ~base_in_adj ~prev_delta ~stream ~delta_frames =
  if List.exists (fun (f : Frame.t) -> match f.kind with Frame.Retract _ -> true | _ -> false) delta_frames then
    None
  else
    let copy_or_new n = function Some h -> Hashtbl.copy h | None -> Hashtbl.create n in
    let row_ov = copy_or_new 32 (Option.map (fun d -> d.row_ov) prev_delta) in
    let out_adj_ov = copy_or_new 32 (Option.map (fun d -> d.out_adj_ov) prev_delta) in
    let in_adj_ov = copy_or_new 32 (Option.map (fun d -> d.in_adj_ov) prev_delta) in
    let out_deg_ov = copy_or_new 32 (Option.map (fun d -> d.out_deg_ov) prev_delta) in
    let in_deg_ov = copy_or_new 32 (Option.map (fun d -> d.in_deg_ov) prev_delta) in
    let touched_types = copy_or_new 8 (Option.map (fun d -> d.touched_types) prev_delta) in
    let get_row id = match Hashtbl.find_opt row_ov id with Some opt -> opt | None -> base_find_row id in
    let get_out id = match Hashtbl.find_opt out_adj_ov id with Some es -> es | None -> base_out_adj id in
    let get_in id = match Hashtbl.find_opt in_adj_ov id with Some es -> es | None -> base_in_adj id in
    let set_in id es = Hashtbl.replace in_adj_ov id es; Hashtbl.replace in_deg_ov id (List.length es) in
    let set_out id es = Hashtbl.replace out_adj_ov id es; Hashtbl.replace out_deg_ov id (List.length es) in
    let changed_tbl = Hashtbl.create 32 and affected = Hashtbl.create 32 in
    List.iter (fun (f : Frame.t) ->
        if String.equal f.stream stream then (
          let id = (f.stream, f.entity_type, f.key) in
          Hashtbl.replace affected id ();
          Hashtbl.replace touched_types f.entity_type ();
          let prev_edges = get_out id in
          (* Remove old outgoing edges from destination in_adj lists *)
          List.iter (fun (e : Reconstruct.graph_edge) ->
              let d = (e.dst_stream, e.dst_type, e.dst_key) in
              let kept = List.filter (fun (ie : Reconstruct.graph_edge) ->
                  not (ie.src_stream = e.src_stream && ie.src_type = e.src_type && ie.src_key = e.src_key)) (get_in d) in
              set_in d kept) prev_edges;
          match f.kind with
          | Frame.Tombstone ->
              Hashtbl.replace row_ov id None;
              Hashtbl.remove changed_tbl id;
              set_out id []
          | Frame.Live | Frame.Omitted _ ->
              let r = Reconstruct.row_of_frame f in
              Hashtbl.replace row_ov id (Some r);
              Hashtbl.replace changed_tbl id r;
              let new_edges = edges_of_row r in
              set_out id new_edges;
              List.iter (fun (e : Reconstruct.graph_edge) ->
                  let d = (e.dst_stream, e.dst_type, e.dst_key) in
                  set_in d (get_in d @ [ e ])) new_edges
          | Frame.Retract _ -> ())) delta_frames;
    ignore get_row;
    let changed_rows = Hashtbl.fold (fun _ r acc -> r :: acc) changed_tbl [] in
    let affected_ids = Hashtbl.fold (fun id () acc -> id :: acc) affected [] in
    Some ({ row_ov; out_adj_ov; in_adj_ov; out_deg_ov; in_deg_ov; touched_types }, changed_rows, affected_ids)

let observe_touched ~lookup_row ~lookup_out touched =
  let obs_of_edge (e : Reconstruct.graph_edge) =
    let mk status : Reconstruct.ref_observation =
      { source_stream = e.src_stream; source_type = e.src_type; source_key = e.src_key; source_rev = e.src_rev;
        edge_kind = e.edge_kind; target_stream = e.dst_stream; target_type = e.dst_type; target_key = e.dst_key; status }
    in
    if e.dst_stream <> e.src_stream then Some (mk Reconstruct.Outside_coverage)
    else
      match lookup_row (e.dst_stream, e.dst_type, e.dst_key) with
      | None -> Some (mk Reconstruct.Unavailable)
      | Some (tr : Reconstruct.rel_row) -> (
          match tr.kind with
          | Frame.Omitted _ -> Some (mk Reconstruct.Unavailable)
          | _ -> (match e.dst_rev with Some cr when cr <> tr.rev -> Some (mk (Reconstruct.Changed { cited_rev = cr; current_rev = tr.rev })) | _ -> None))
  in
  let seen = Hashtbl.create 32 and out = ref [] in
  Hashtbl.iter (fun id () ->
      List.iter (fun (e : Reconstruct.graph_edge) ->
          let ek = (e.src_stream, e.src_type, e.src_key, e.edge_kind, e.dst_stream, e.dst_type, e.dst_key, e.dst_rev) in
          if not (Hashtbl.mem seen ek) then (Hashtbl.replace seen ek (); Option.iter (fun o -> out := o :: !out) (obs_of_edge e)))
        (lookup_out id)) touched;
  List.sort compare !out
