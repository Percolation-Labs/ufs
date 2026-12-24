(* Bitemporal relational & reference-graph projector over one stream, with
   half-open valid intervals, partial-interval corrections, bounded tombstones,
   configurable retractions and neutral reference observations. *)

type retraction_policy =
  | Reappear_earlier
  | Suppress

type rel_row = {
  stream : string;
  entity_type : string;
  key : string;
  epoch : int64;
  rev : int64;
  lsn : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  kind : Frame.kind;
  schema : string;
  author : string;
  basis : Frame.cursor list;
  payload : string;
  refs : Frame.ref_edge list;
}

type graph_edge = {
  src_stream : string;
  src_type : string;
  src_key : string;
  src_rev : int64;
  edge_kind : string;
  dst_stream : string;
  dst_type : string;
  dst_key : string;
  dst_rev : int64 option;
}

type ref_status =
  | Changed of { cited_rev : int64; current_rev : int64 }
  | Retracted of { cited_lsn : int64 }
  | Unavailable
  | Outside_coverage

type ref_observation = {
  source_stream : string;
  source_type : string;
  source_key : string;
  source_rev : int64;
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  status : ref_status;
}

type snapshot = {
  lineage : string;
  stream : string;
  projector_version : string;
  known_at : int64;
  valid_at : int64;
  segments_scanned : int;
  segments_pruned : int;
  rows : rel_row list;
  edges : graph_edge list;
  ref_observations : ref_observation list;
  canonical_hash : string;
}

let projector_version = "reconstruct.v2+" ^ String.sub Projector_source.digest 0 16

let compare_frame_order (a : Frame.t) (b : Frame.t) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match Int64.compare a.epoch b.epoch with
      | 0 -> Int64.compare a.lsn b.lsn
      | c -> c)
  | c -> c

let dedup_sorted_frames (frames : Frame.t list) : Frame.t list =
  let rec loop acc = function
    | [] -> List.rev acc
    | [ x ] -> List.rev (x :: acc)
    | x :: (y :: _ as rest) ->
        if compare_frame_order x y = 0 then loop acc rest
        else loop (x :: acc) rest
  in
  loop [] frames

let is_strictly_sorted cmp = function
  | [] | [ _ ] -> true
  | x :: tl ->
      let rec loop prev = function [] -> true | y :: rest -> cmp prev y < 0 && loop y rest in
      loop x tl

let merge_arrays cmp a b =
  let na = Array.length a and nb = Array.length b in
  if na = 0 then b else if nb = 0 then a
  else
    let out = Array.make (na + nb) (Array.unsafe_get a 0) in
    let i = ref 0 and j = ref 0 and k = ref 0 in
    while !i < na && !j < nb do
      let va = Array.unsafe_get a !i and vb = Array.unsafe_get b !j in
      if cmp va vb <= 0 then (Array.unsafe_set out !k va; incr i) else (Array.unsafe_set out !k vb; incr j);
      incr k
    done;
    while !i < na do Array.unsafe_set out !k (Array.unsafe_get a !i); incr i; incr k done;
    while !j < nb do Array.unsafe_set out !k (Array.unsafe_get b !j); incr j; incr k done;
    out

let par_sort_array cmp arr =
  let n = Array.length arr in
  if n < 16_384 then (Array.sort cmp arr; arr)
  else
    let n_dom = min 8 (Domain.recommended_domain_count ()) in
    let step = (n + n_dom - 1) / n_dom in
    let chunks =
      List.init n_dom (fun d -> let lo = min n (d * step) in (lo, min n (lo + step)))
      |> List.filter_map (fun (lo, hi) -> if lo < hi then Some (Array.sub arr lo (hi - lo)) else None)
    in
    let sorted = match chunks with [] -> [] | c0 :: rest ->
      let hs = List.map (fun c -> Domain.spawn (fun () -> Array.sort cmp c; c)) rest in
      Array.sort cmp c0; c0 :: List.map Domain.join hs
    in
    let rec pair acc = function [] -> List.rev acc | [ a ] -> List.rev (a :: acc) | a :: b :: tl -> pair (merge_arrays cmp a b :: acc) tl in
    let rec reduce = function [] -> [||] | [ a ] -> a | xs -> reduce (pair [] xs) in
    reduce sorted

let single_stream (frames : Frame.t list) : string * string =
  match frames with
  | [] -> ("", "")
  | (f0 : Frame.t) :: rest ->
      let lin = f0.lineage and st = f0.stream in
      if List.for_all (fun (f : Frame.t) -> String.equal f.lineage lin && String.equal f.stream st) rest then (lin, st)
      else invalid_arg "Reconstruct: frames span more than one lineage/stream"

let row_of_frame (f : Frame.t) : rel_row =
  { stream = f.stream; entity_type = f.entity_type; key = f.key; epoch = f.epoch; rev = f.rev; lsn = f.lsn;
    valid_from_ms = f.valid_from_ms; valid_to_ms = f.valid_to_ms; kind = f.kind; schema = f.schema;
    author = f.author; basis = f.basis; payload = f.payload; refs = f.refs }

let compare_opt_int64 a b = match (a, b) with None, None -> 0 | None, Some _ -> -1 | Some _, None -> 1 | Some x, Some y -> Int64.compare x y
let compare_row (a : rel_row) (b : rel_row) =
  match String.compare a.stream b.stream with 0 -> (match String.compare a.entity_type b.entity_type with 0 -> String.compare a.key b.key | c -> c) | c -> c

let compare_edge (a : graph_edge) (b : graph_edge) : int =
  let c = String.compare a.src_stream b.src_stream in if c <> 0 then c else
  let c = String.compare a.src_type b.src_type in if c <> 0 then c else
  let c = String.compare a.src_key b.src_key in if c <> 0 then c else
  let c = String.compare a.edge_kind b.edge_kind in if c <> 0 then c else
  let c = String.compare a.dst_stream b.dst_stream in if c <> 0 then c else
  let c = String.compare a.dst_type b.dst_type in if c <> 0 then c else
  let c = String.compare a.dst_key b.dst_key in if c <> 0 then c else
  compare_opt_int64 a.dst_rev b.dst_rev

let compare_status (a : ref_status) (b : ref_status) : int =
  match (a, b) with
  | Changed x, Changed y -> let c = Int64.compare x.cited_rev y.cited_rev in if c <> 0 then c else Int64.compare x.current_rev y.current_rev
  | Changed _, _ -> -1 | _, Changed _ -> 1
  | Retracted x, Retracted y -> Int64.compare x.cited_lsn y.cited_lsn
  | Retracted _, _ -> -1 | _, Retracted _ -> 1
  | Unavailable, Unavailable -> 0 | Unavailable, _ -> -1 | _, Unavailable -> 1
  | Outside_coverage, Outside_coverage -> 0

let compare_observation (a : ref_observation) (b : ref_observation) : int =
  let c = String.compare a.source_stream b.source_stream in if c <> 0 then c else
  let c = String.compare a.source_type b.source_type in if c <> 0 then c else
  let c = String.compare a.source_key b.source_key in if c <> 0 then c else
  let c = String.compare a.edge_kind b.edge_kind in if c <> 0 then c else
  let c = String.compare a.target_stream b.target_stream in if c <> 0 then c else
  let c = String.compare a.target_type b.target_type in if c <> 0 then c else
  let c = String.compare a.target_key b.target_key in if c <> 0 then c else
  compare_status a.status b.status

let kind_to_string = function
  | Frame.Live -> "LIVE"
  | Frame.Tombstone -> "TOMBSTONE"
  | Frame.Retract lsn -> Printf.sprintf "RETRACT(%Ld)" lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      Printf.sprintf "OMITTED(%d,%s,%s)" size digest_hex reason

let policy_to_string = function
  | Reappear_earlier -> "reappear_earlier"
  | Suppress -> "suppress"

let status_to_string = function
  | Changed { cited_rev; current_rev } ->
      Printf.sprintf "changed(%Ld->%Ld)" cited_rev current_rev
  | Retracted { cited_lsn } -> Printf.sprintf "retracted(lsn=%Ld)" cited_lsn
  | Unavailable -> "unavailable"
  | Outside_coverage -> "outside_coverage"

let opt_int64_to_string = function
  | None -> "inf"
  | Some v -> Int64.to_string v

let cursor_to_string (c : Frame.cursor) =
  Printf.sprintf "%d:%s/%d:%s@%Ld.%Ld" (String.length c.lineage) c.lineage
    (String.length c.stream) c.stream c.epoch c.lsn

let format_row_part buf (r : rel_row) =
  Buffer.clear buf;
  Buffer.add_string buf "row|"; Buffer.add_string buf r.stream; Buffer.add_char buf '/';
  Buffer.add_string buf r.entity_type; Buffer.add_char buf ':'; Buffer.add_string buf r.key;
  Buffer.add_string buf "|e="; Buffer.add_string buf (Int64.to_string r.epoch);
  Buffer.add_string buf "|r="; Buffer.add_string buf (Int64.to_string r.rev);
  Buffer.add_string buf "|lsn="; Buffer.add_string buf (Int64.to_string r.lsn);
  Buffer.add_string buf "|["; Buffer.add_string buf (Int64.to_string r.valid_from_ms);
  Buffer.add_char buf ','; Buffer.add_string buf (opt_int64_to_string r.valid_to_ms);
  Buffer.add_string buf ")|"; Buffer.add_string buf (kind_to_string r.kind);
  Buffer.add_string buf "|\""; Buffer.add_string buf (String.escaped r.schema);
  Buffer.add_string buf "\"|\""; Buffer.add_string buf (String.escaped r.author);
  Buffer.add_string buf "\"|";
  List.iteri (fun i c -> if i > 0 then Buffer.add_char buf ';'; Buffer.add_string buf (cursor_to_string c)) r.basis;
  Buffer.add_char buf '|'; Buffer.add_string buf r.payload; Buffer.add_char buf '|';
  List.iteri (fun i (e : Frame.ref_edge) ->
      if i > 0 then Buffer.add_char buf ';';
      Buffer.add_string buf e.edge_kind; Buffer.add_string buf "->"; Buffer.add_string buf e.target_stream;
      Buffer.add_char buf '/'; Buffer.add_string buf e.target_type; Buffer.add_char buf ':';
      Buffer.add_string buf e.target_key; Buffer.add_char buf '@'; Buffer.add_string buf (opt_int64_to_string e.target_rev)) r.refs;
  Buffer.contents buf

let compute_canonical_hash ?(projector_version = projector_version) ~lineage ~stream
    ~retraction_policy ~known_at ~valid_at ~(rows : rel_row list)
    ~(observations : ref_observation list) () : string =
  let header =
    Printf.sprintf "snap|lin=%s|stream=%s|proj=%s|pol=%s|k=%Ld|v=%Ld" lineage stream
      projector_version (policy_to_string retraction_policy) known_at valid_at
  in
  let row_arr = Array.of_list rows in
  let n = Array.length row_arr in
  let row_parts =
    if n < 16_384 then (
      let buf = Buffer.create 256 in
      List.init n (fun i -> format_row_part buf (Array.unsafe_get row_arr i)))
    else
      let n_dom = min 8 (Domain.recommended_domain_count ()) in
      let step = (n + n_dom - 1) / n_dom in
      let ranges = List.init n_dom (fun d -> let lo = min n (d * step) in (lo, min n (lo + step)))
                   |> List.filter (fun (l, h) -> l < h) in
      let run (lo, hi) =
        let buf = Buffer.create 256 in
        List.init (hi - lo) (fun k -> format_row_part buf (Array.unsafe_get row_arr (lo + k)))
      in
      match ranges with
      | [] -> []
      | r0 :: rest ->
          let hs = List.map (fun r -> Domain.spawn (fun () -> run r)) rest in
          let p0 = run r0 in
          List.concat (p0 :: List.map Domain.join hs)
  in
  let obs_parts =
    List.map
      (fun (o : ref_observation) ->
        Printf.sprintf "obs|%s/%s:%s@%Ld|%s->%s/%s:%s|%s" o.source_stream
          o.source_type o.source_key o.source_rev o.edge_kind
          o.target_stream o.target_type o.target_key (status_to_string o.status))
      observations
  in
  Crc.blake2b_256_hex (header :: (row_parts @ obs_parts))

let compare_ref_edge (a : Frame.ref_edge) (b : Frame.ref_edge) : int =
  match String.compare a.edge_kind b.edge_kind with
  | 0 -> (match String.compare a.target_stream b.target_stream with
      | 0 -> (match String.compare a.target_type b.target_type with
          | 0 -> (match String.compare a.target_key b.target_key with
              | 0 -> compare_opt_int64 a.target_rev b.target_rev | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

let edges_of_sorted_rows (rows : rel_row list) : graph_edge list =
  let acc = ref [] in
  List.iter (fun (r : rel_row) ->
      match r.refs with
      | [] -> ()
      | [ e ] ->
          acc := { src_stream = r.stream; src_type = r.entity_type; src_key = r.key; src_rev = r.rev;
                   edge_kind = e.edge_kind; dst_stream = e.target_stream; dst_type = e.target_type;
                   dst_key = e.target_key; dst_rev = e.target_rev } :: !acc
      | rs ->
          List.iter (fun (e : Frame.ref_edge) ->
              acc := { src_stream = r.stream; src_type = r.entity_type; src_key = r.key; src_rev = r.rev;
                       edge_kind = e.edge_kind; dst_stream = e.target_stream; dst_type = e.target_type;
                       dst_key = e.target_key; dst_rev = e.target_rev } :: !acc)
            (List.sort compare_ref_edge rs)) rows;
  List.rev !acc

let edges_of_rows (rows : rel_row list) : graph_edge list =
  rows
  |> List.concat_map (fun (r : rel_row) ->
         List.map (fun (e : Frame.ref_edge) ->
             { src_stream = r.stream; src_type = r.entity_type; src_key = r.key; src_rev = r.rev;
               edge_kind = e.edge_kind; dst_stream = e.target_stream; dst_type = e.target_type;
               dst_key = e.target_key; dst_rev = e.target_rev }) r.refs)
  |> List.sort compare_edge

let assemble_sorted ~lineage ~stream ~retraction_policy ~known_at ~valid_at ~segments_scanned
    ~segments_pruned ~rows ~edges observations : snapshot =
  let ref_observations = List.sort compare_observation observations in
  let canonical_hash =
    compute_canonical_hash ~lineage ~stream ~retraction_policy ~known_at ~valid_at ~rows
      ~observations:ref_observations ()
  in
  { lineage; stream; projector_version; known_at; valid_at; segments_scanned; segments_pruned;
    rows; edges; ref_observations; canonical_hash }

let assemble ~lineage ~stream ~retraction_policy ~known_at ~valid_at ~segments_scanned
    ~segments_pruned rows observations : snapshot =
  let rows = List.sort compare_row rows in
  assemble_sorted ~lineage ~stream ~retraction_policy ~known_at ~valid_at ~segments_scanned
    ~segments_pruned ~rows ~edges:(edges_of_rows rows) observations

let reconstruct_core ?scope ?(retraction_policy = Reappear_earlier) ~known_at ~valid_at
    ~segments_scanned ~segments_pruned (frames : Frame.t list) : snapshot =
  let sorted_all =
    if is_strictly_sorted compare_frame_order frames then frames
    else
      let arr = par_sort_array compare_frame_order (Array.of_list frames) in
      dedup_sorted_frames (Array.to_list arr)
  in
  let lineage, stream =
    match (scope, sorted_all) with
    | Some id, [] -> id
    | Some id, _ when single_stream sorted_all <> id ->
        invalid_arg "Reconstruct: frames do not belong to the requested stream"
    | _ -> single_stream sorted_all
  in
  let all_known = List.for_all (fun (f : Frame.t) -> f.lsn <= known_at) sorted_all in
  let known_frames = if all_known then sorted_all else List.filter (fun (f : Frame.t) -> f.lsn <= known_at) sorted_all in
  (* Pass 1: Collect active retractions at (known_at, valid_at). *)
  let any_retract_frame = List.exists (fun (f : Frame.t) -> match f.kind with Frame.Retract _ -> true | _ -> false) known_frames in
  let retracted : (string * int64, unit) Hashtbl.t = Hashtbl.create (if any_retract_frame then 32 else 1) in
  if any_retract_frame then
    List.iter (fun (f : Frame.t) ->
        match f.kind with
        | Frame.Retract target_lsn ->
            if Frame.is_valid_at ~valid_at f && not (Hashtbl.mem retracted (f.stream, f.lsn)) then
              Hashtbl.replace retracted (f.stream, target_lsn) ()
        | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ()) (List.rev known_frames);
  let has_retracts = Hashtbl.length retracted > 0 in
  let n_known = List.length known_frames in
  let rev_to_lsn : (string * string * string * int64, int64) Hashtbl.t =
    Hashtbl.create (if has_retracts then max 64 n_known else 1)
  in
  if has_retracts then
    List.iter (fun (f : Frame.t) ->
        match f.kind with
        | Frame.Live | Frame.Omitted _ -> Hashtbl.replace rev_to_lsn (f.stream, f.entity_type, f.key, f.rev) f.lsn
        | Frame.Tombstone | Frame.Retract _ -> ()) known_frames;
  (* Pass 2: Deterministic fold over frames valid at valid_at using 2-level type->key tables (zero composite_key allocs). *)
  let by_type : (string, (string, rel_row) Hashtbl.t) Hashtbl.t = Hashtbl.create 16 in
  let get_type_tbl et =
    match Hashtbl.find_opt by_type et with
    | Some t -> t
    | None -> let t = Hashtbl.create (max 64 (min n_known 65_536)) in Hashtbl.replace by_type et t; t
  in
  let find_row_tbl et k = match Hashtbl.find_opt by_type et with None -> None | Some t -> Hashtbl.find_opt t k in
  let retracted_key_lsn : (string * string, int64) Hashtbl.t = Hashtbl.create (if has_retracts then 32 else 1) in
  List.iter (fun (f : Frame.t) ->
      if Frame.is_valid_at ~valid_at f then
        let is_retracted = has_retracts && Hashtbl.mem retracted (f.stream, f.lsn) in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reappear_earlier when is_retracted -> ()
            | Reappear_earlier | Suppress ->
                (match Hashtbl.find_opt by_type f.entity_type with Some t -> Hashtbl.remove t f.key | None -> ());
                if has_retracts then Hashtbl.remove retracted_key_lsn (f.entity_type, f.key))
        | Frame.Live | Frame.Omitted _ -> (
            let tbl = get_type_tbl f.entity_type in
            match retraction_policy with
            | Reappear_earlier ->
                if is_retracted then Hashtbl.replace retracted_key_lsn (f.entity_type, f.key) f.lsn
                else (Hashtbl.replace tbl f.key (row_of_frame f); if has_retracts then Hashtbl.remove retracted_key_lsn (f.entity_type, f.key))
            | Suppress ->
                if is_retracted then (Hashtbl.remove tbl f.key; Hashtbl.replace retracted_key_lsn (f.entity_type, f.key) f.lsn)
                else (Hashtbl.replace tbl f.key (row_of_frame f); if has_retracts then Hashtbl.remove retracted_key_lsn (f.entity_type, f.key))))
    known_frames;
  let total_rows = Hashtbl.fold (fun _ t acc -> acc + Hashtbl.length t) by_type 0 in
  let rows =
    if total_rows = 0 then []
    else
      let dummy = ref None in
      Hashtbl.iter (fun _ t -> if !dummy = None then Hashtbl.iter (fun _ r -> if !dummy = None then dummy := Some r) t) by_type;
      let arr = Array.make total_rows (Option.get !dummy) and pos = ref 0 in
      Hashtbl.iter (fun _ t -> Hashtbl.iter (fun _ r -> Array.unsafe_set arr !pos r; incr pos) t) by_type;
      Array.to_list (par_sort_array compare_row arr)
  in
  let edges = edges_of_sorted_rows rows in
  (* Pass 3: Neutral reference observations; judging them is the application's. *)
  let observe_edge (e : graph_edge) : ref_observation option =
    let mk status =
      Some { source_stream = e.src_stream; source_type = e.src_type; source_key = e.src_key;
             source_rev = e.src_rev; edge_kind = e.edge_kind; target_stream = e.dst_stream;
             target_type = e.dst_type; target_key = e.dst_key; status }
    in
    if e.dst_stream <> e.src_stream then mk Outside_coverage
    else
    match e.dst_rev with
    | Some cited_rev -> (
        match (if has_retracts then Hashtbl.find_opt rev_to_lsn (e.dst_stream, e.dst_type, e.dst_key, cited_rev) else None) with
        | Some cited_lsn when Hashtbl.mem retracted (e.dst_stream, cited_lsn) -> mk (Retracted { cited_lsn })
        | _ -> (
            match find_row_tbl e.dst_type e.dst_key with
            | None -> mk Unavailable
            | Some target_row ->
                if target_row.rev <> cited_rev then mk (Changed { cited_rev; current_rev = target_row.rev })
                else (match target_row.kind with Frame.Omitted _ -> mk Unavailable | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)))
    | None -> (
        match find_row_tbl e.dst_type e.dst_key with
        | Some target_row -> (match target_row.kind with Frame.Omitted _ -> mk Unavailable | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
        | None -> (
            match (if has_retracts then Hashtbl.find_opt retracted_key_lsn (e.dst_type, e.dst_key) else None) with
            | Some cited_lsn -> mk (Retracted { cited_lsn })
            | None -> mk Unavailable))
  in
  assemble_sorted ~lineage ~stream ~retraction_policy ~known_at ~valid_at ~segments_scanned
    ~segments_pruned ~rows ~edges (List.filter_map observe_edge edges)

let reconstruct_at_time ?scope ?(retraction_policy = Reappear_earlier) ~known_at ~valid_at
    (frames : Frame.t list) : snapshot =
  reconstruct_core ?scope ~retraction_policy ~known_at ~valid_at ~segments_scanned:0
    ~segments_pruned:0 frames

let reconstruct_segments ?(retraction_policy = Reappear_earlier) ~committed_frontier ~known_at
    ~valid_at (segments : Segment.t list) : snapshot =
  let effective_known_at = Int64.min known_at committed_frontier in
  let scanned = ref 0 in
  let pruned = ref 0 in
  let collected = ref [] in
  List.iter
    (fun (seg : Segment.t) ->
      if
        not
          (Segment.may_overlap_bitemporal ~known_at:effective_known_at ~valid_at
             seg)
      then incr pruned
      else (
        incr scanned;
        let frames = Segment.committed_frames seg ~up_to_lsn:committed_frontier in
        collected := List.rev_append frames !collected))
    segments;
  reconstruct_core ~retraction_policy
    ~known_at:effective_known_at ~valid_at ~segments_scanned:!scanned
    ~segments_pruned:!pruned !collected

let find_row ?stream ~entity_type ~key (snap : snapshot) : rel_row option =
  List.find_opt
    (fun (r : rel_row) ->
      r.entity_type = entity_type
      && r.key = key
      && match stream with None -> true | Some s -> r.stream = s)
    snap.rows

let reachable_subgraph (snap : snapshot) ~start_type ~start_key ~max_depth :
    graph_edge list =
  if max_depth <= 0 then []
  else
    let adj : (string * string * string, graph_edge list) Hashtbl.t =
      Hashtbl.create 32
    in
    List.iter
      (fun (e : graph_edge) ->
        let node = (e.src_stream, e.src_type, e.src_key) in
        let existing = Option.value (Hashtbl.find_opt adj node) ~default:[] in
        Hashtbl.replace adj node (e :: existing))
      snap.edges;
    (* Preserve deterministic edge order per source node. *)
    Hashtbl.filter_map_inplace (fun _ es -> Some (List.rev es)) adj;

    let seed_streams =
      let from_rows =
        snap.rows
        |> List.filter_map (fun (r : rel_row) ->
               if r.entity_type = start_type && r.key = start_key then
                 Some r.stream
               else None)
      in
      let from_edges =
        snap.edges
        |> List.filter_map (fun (e : graph_edge) ->
               if e.src_type = start_type && e.src_key = start_key then
                 Some e.src_stream
               else None)
      in
      List.sort_uniq String.compare (from_rows @ from_edges)
    in
    let visited : (string * string * string, unit) Hashtbl.t =
      Hashtbl.create 32
    in
    let queue : ((string * string * string) * int) Queue.t = Queue.create () in
    List.iter
      (fun s ->
        let node = (s, start_type, start_key) in
        if not (Hashtbl.mem visited node) then (
          Hashtbl.replace visited node ();
          Queue.push (node, 0) queue))
      seed_streams;

    let acc = ref [] in
    while not (Queue.is_empty queue) do
      let node, depth = Queue.pop queue in
      if depth < max_depth then
        match Hashtbl.find_opt adj node with
        | None -> ()
        | Some outgoing ->
            List.iter
              (fun (e : graph_edge) ->
                acc := e :: !acc;
                let dst = (e.dst_stream, e.dst_type, e.dst_key) in
                if not (Hashtbl.mem visited dst) then (
                  Hashtbl.replace visited dst ();
                  Queue.push (dst, depth + 1) queue))
              outgoing
    done;
    List.rev !acc

let canonical_hash (snap : snapshot) : string = snap.canonical_hash

let recompute_hash ~retraction_policy (s : snapshot) : string =
  compute_canonical_hash ~projector_version:s.projector_version ~lineage:s.lineage
    ~stream:s.stream ~retraction_policy ~known_at:s.known_at ~valid_at:s.valid_at ~rows:s.rows
    ~observations:s.ref_observations ()
