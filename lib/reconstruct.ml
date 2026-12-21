(* Fast bitemporal relational model reconstruction at time t + causal graph projection + stale-decision detection. *)

type rel_row = {
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  payload : string;
  refs : Frame.ref_edge list;
}

type graph_edge = {
  src_type : string;
  src_key : string;
  src_rev : int64;
  edge_kind : string;
  dst_type : string;
  dst_key : string;
  dst_rev : int64 option;
}

type stale_decision = {
  decision_key : string;
  decision_rev : int64;
  edge_kind : string;
  target_key : string;
  cited_rev : int64;
  current_rev : int64;
}

type snapshot = {
  known_at : int64;
  valid_at : int64;
  segments_scanned : int;
  segments_pruned : int;
  rows : rel_row list;
  edges : graph_edge list;
  stale_decisions : stale_decision list;
}

let reconstruct_at_time ~known_at ~valid_at (segments : Segment.t list) : snapshot =
  let scanned = ref 0 in
  let pruned = ref 0 in
  let row_tbl : (string, rel_row) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun (seg : Segment.t) ->
      if not (Segment.may_overlap_bitemporal ~known_at ~valid_at seg) then incr pruned
      else (
        incr scanned;
        List.iter
          (fun (f : Frame.t) ->
            if f.lsn <= known_at && Frame.is_valid_at ~valid_at f then
              let ck = Frame.composite_key ~entity_type:f.entity_type ~key:f.key in
              match f.kind with
              | Frame.Tombstone -> Hashtbl.remove row_tbl ck
              | Frame.Live | Frame.Omitted _ ->
                  Hashtbl.replace row_tbl ck
                    {
                      entity_type = f.entity_type;
                      key = f.key;
                      rev = f.rev;
                      lsn = f.lsn;
                      valid_from_ms = f.valid_from_ms;
                      valid_to_ms = f.valid_to_ms;
                      payload = f.payload;
                      refs = f.refs;
                    })
          (Segment.frames seg)))
    segments;
  let rows =
    Hashtbl.fold (fun _ r acc -> r :: acc) row_tbl []
    |> List.sort (fun a b ->
           match String.compare a.entity_type b.entity_type with
           | 0 -> String.compare a.key b.key
           | c -> c)
  in
  let edges =
    List.concat_map
      (fun (r : rel_row) ->
        List.map
          (fun (e : Frame.ref_edge) ->
            {
              src_type = r.entity_type;
              src_key = r.key;
              src_rev = r.rev;
              edge_kind = e.edge_kind;
              dst_type = e.target_type;
              dst_key = e.target_key;
              dst_rev = e.target_rev;
            })
          r.refs)
      rows
  in
  let stale_decisions =
    List.filter_map
      (fun (e : graph_edge) ->
        match e.dst_rev with
        | None -> None
        | Some cited_rev -> (
            let target_ck = Frame.composite_key ~entity_type:e.dst_type ~key:e.dst_key in
            match Hashtbl.find_opt row_tbl target_ck with
            | Some target_row when target_row.rev > cited_rev ->
                Some
                  {
                    decision_key = e.src_key;
                    decision_rev = e.src_rev;
                    edge_kind = e.edge_kind;
                    target_key = e.dst_key;
                    cited_rev;
                    current_rev = target_row.rev;
                  }
            | _ -> None))
      edges
  in
  {
    known_at;
    valid_at;
    segments_scanned = !scanned;
    segments_pruned = !pruned;
    rows;
    edges;
    stale_decisions;
  }

let find_row (snap : snapshot) ~entity_type ~key : rel_row option =
  List.find_opt (fun r -> r.entity_type = entity_type && r.key = key) snap.rows

let canonical_hash (snap : snapshot) : string =
  let parts =
    List.map
      (fun r ->
        Printf.sprintf "%s:%s@r%Ld(lsn=%Ld)=%s" r.entity_type r.key r.rev r.lsn r.payload)
      snap.rows
  in
  Crc.blake2b_256_hex parts
