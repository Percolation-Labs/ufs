(* Bitemporal relational & causal-graph projector with half-open valid intervals,
   partial-interval corrections, bounded tombstones, configurable retractions,
   neutral evidence observations, and a separate UFD policy tier. *)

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

type evidence_status =
  | Changed of { cited_rev : int64; current_rev : int64 }
  | Retracted of { cited_lsn : int64 }
  | Unavailable

type evidence_observation = {
  decision_stream : string;
  decision_type : string;
  decision_key : string;
  decision_rev : int64;
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  status : evidence_status;
}

type ufd_action =
  | Retain of string
  | Reconsider of string
  | Supersede of { reason : string }

type snapshot = {
  lineage : string;
  projector_version : string;
  known_at : int64;
  valid_at : int64;
  segments_scanned : int;
  segments_pruned : int;
  rows : rel_row list;
  edges : graph_edge list;
  evidence_observations : evidence_observation list;
  canonical_hash : string;
}

let default_projector_version = "reconstruct.v1"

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

let derive_lineage (explicit : string option) (frames : Frame.t list) : string =
  match explicit with
  | Some l -> l
  | None ->
      let unique =
        frames
        |> List.filter_map (fun (f : Frame.t) ->
               if String.length f.lineage > 0 then Some f.lineage else None)
        |> List.sort_uniq String.compare
      in
      String.concat "," unique

let row_of_frame (f : Frame.t) : rel_row =
  {
    stream = f.stream;
    entity_type = f.entity_type;
    key = f.key;
    epoch = f.epoch;
    rev = f.rev;
    lsn = f.lsn;
    valid_from_ms = f.valid_from_ms;
    valid_to_ms = f.valid_to_ms;
    kind = f.kind;
    payload = f.payload;
    refs = f.refs;
  }

let compare_opt_int64 (a : int64 option) (b : int64 option) : int =
  match (a, b) with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> Int64.compare x y

let compare_row (a : rel_row) (b : rel_row) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match String.compare a.entity_type b.entity_type with
      | 0 -> String.compare a.key b.key
      | c -> c)
  | c -> c

let compare_edge (a : graph_edge) (b : graph_edge) : int =
  match String.compare a.src_stream b.src_stream with
  | 0 -> (
      match String.compare a.src_type b.src_type with
      | 0 -> (
          match String.compare a.src_key b.src_key with
          | 0 -> (
              match String.compare a.edge_kind b.edge_kind with
              | 0 -> (
                  match String.compare a.dst_stream b.dst_stream with
                  | 0 -> (
                      match String.compare a.dst_type b.dst_type with
                      | 0 -> (
                          match String.compare a.dst_key b.dst_key with
                          | 0 -> compare_opt_int64 a.dst_rev b.dst_rev
                          | c -> c)
                      | c -> c)
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

let compare_status (a : evidence_status) (b : evidence_status) : int =
  match (a, b) with
  | Changed x, Changed y -> (
      match Int64.compare x.cited_rev y.cited_rev with
      | 0 -> Int64.compare x.current_rev y.current_rev
      | c -> c)
  | Changed _, _ -> -1
  | _, Changed _ -> 1
  | Retracted x, Retracted y -> Int64.compare x.cited_lsn y.cited_lsn
  | Retracted _, _ -> -1
  | _, Retracted _ -> 1
  | Unavailable, Unavailable -> 0

let compare_observation (a : evidence_observation) (b : evidence_observation) : int =
  match String.compare a.decision_stream b.decision_stream with
  | 0 -> (
      match String.compare a.decision_type b.decision_type with
      | 0 -> (
          match String.compare a.decision_key b.decision_key with
          | 0 -> (
              match String.compare a.edge_kind b.edge_kind with
              | 0 -> (
                  match String.compare a.target_stream b.target_stream with
                  | 0 -> (
                      match String.compare a.target_type b.target_type with
                      | 0 -> (
                          match String.compare a.target_key b.target_key with
                          | 0 -> compare_status a.status b.status
                          | c -> c)
                      | c -> c)
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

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

let opt_int64_to_string = function
  | None -> "inf"
  | Some v -> Int64.to_string v

let compute_canonical_hash ~lineage ~projector_version ~retraction_policy
    ~known_at ~valid_at ~(rows : rel_row list)
    ~(observations : evidence_observation list) : string =
  let header =
    Printf.sprintf "snap|lin=%s|proj=%s|pol=%s|k=%Ld|v=%Ld" lineage
      projector_version (policy_to_string retraction_policy) known_at valid_at
  in
  let row_parts =
    List.map
      (fun (r : rel_row) ->
        let refs_s =
          r.refs
          |> List.map (fun (e : Frame.ref_edge) ->
                 Printf.sprintf "%s->%s/%s:%s@%s" e.edge_kind e.target_stream
                   e.target_type e.target_key (opt_int64_to_string e.target_rev))
          |> String.concat ";"
        in
        Printf.sprintf "row|%s/%s:%s|e=%Ld|r=%Ld|lsn=%Ld|[%Ld,%s)|%s|%s|%s"
          r.stream r.entity_type r.key r.epoch r.rev r.lsn r.valid_from_ms
          (opt_int64_to_string r.valid_to_ms)
          (kind_to_string r.kind) r.payload refs_s)
      rows
  in
  let obs_parts =
    List.map
      (fun (o : evidence_observation) ->
        Printf.sprintf "obs|%s/%s:%s@%Ld|%s->%s/%s:%s|%s" o.decision_stream
          o.decision_type o.decision_key o.decision_rev o.edge_kind
          o.target_stream o.target_type o.target_key (status_to_string o.status))
      observations
  in
  Crc.blake2b_256_hex (header :: (row_parts @ obs_parts))

let reconstruct_core ?lineage ?(projector_version = default_projector_version)
    ?(retraction_policy = Reappear_earlier) ~known_at ~valid_at
    ~segments_scanned ~segments_pruned (frames : Frame.t list) : snapshot =
  (* Always sort deterministically by (stream, epoch, lsn) so output is
     independent of segment enumeration or input list order. *)
  let sorted_all = frames |> List.sort compare_frame_order |> dedup_sorted_frames in
  let lineage = derive_lineage lineage sorted_all in
  let known_frames =
    List.filter (fun (f : Frame.t) -> f.lsn <= known_at) sorted_all
  in
  (* Pass 1: Collect active retractions at (known_at, valid_at).
     Scanning in reverse order naturally supports retraction of a retraction. *)
  let retracted : (string * int64, unit) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn ->
          if
            Frame.is_valid_at ~valid_at f
            && not (Hashtbl.mem retracted (f.stream, f.lsn))
          then Hashtbl.replace retracted (f.stream, target_lsn) ()
      | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ())
    (List.rev known_frames);

  (* Index committed assertions by (stream, entity_type, key, rev) -> lsn so
     evidence observations can distinguish Retracted vs Unavailable even when
     a cited revision is no longer present in row_tbl. *)
  let rev_to_lsn : (string * string * string * int64, int64) Hashtbl.t =
    Hashtbl.create 64
  in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Live | Frame.Omitted _ ->
          Hashtbl.replace rev_to_lsn (f.stream, f.entity_type, f.key, f.rev) f.lsn
      | Frame.Tombstone | Frame.Retract _ -> ())
    known_frames;

  (* Pass 2: Deterministic fold over frames valid at valid_at. *)
  let row_tbl : (string, rel_row) Hashtbl.t = Hashtbl.create 64 in
  let retracted_key_lsn : (string, int64) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (f : Frame.t) ->
      if Frame.is_valid_at ~valid_at f then
        let ck =
          Frame.composite_key ~stream:f.stream ~entity_type:f.entity_type
            ~key:f.key
        in
        let is_retracted = Hashtbl.mem retracted (f.stream, f.lsn) in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reappear_earlier when is_retracted -> ()
            | Reappear_earlier | Suppress ->
                Hashtbl.remove row_tbl ck;
                Hashtbl.remove retracted_key_lsn ck)
        | Frame.Live | Frame.Omitted _ -> (
            match retraction_policy with
            | Reappear_earlier ->
                if is_retracted then
                  Hashtbl.replace retracted_key_lsn ck f.lsn
                else (
                  Hashtbl.replace row_tbl ck (row_of_frame f);
                  Hashtbl.remove retracted_key_lsn ck)
            | Suppress ->
                if is_retracted then (
                  Hashtbl.remove row_tbl ck;
                  Hashtbl.replace retracted_key_lsn ck f.lsn)
                else (
                  Hashtbl.replace row_tbl ck (row_of_frame f);
                  Hashtbl.remove retracted_key_lsn ck)))
    known_frames;

  let rows =
    Hashtbl.fold (fun _ r acc -> r :: acc) row_tbl [] |> List.sort compare_row
  in
  let edges =
    rows
    |> List.concat_map (fun (r : rel_row) ->
           List.map
             (fun (e : Frame.ref_edge) ->
               {
                 src_stream = r.stream;
                 src_type = r.entity_type;
                 src_key = r.key;
                 src_rev = r.rev;
                 edge_kind = e.edge_kind;
                 dst_stream = e.target_stream;
                 dst_type = e.target_type;
                 dst_key = e.target_key;
                 dst_rev = e.target_rev;
               })
             r.refs)
    |> List.sort compare_edge
  in

  (* Pass 3: Neutral evidence observations (never marks decisions invalid). *)
  let observe_edge (e : graph_edge) : evidence_observation option =
    let target_ck =
      Frame.composite_key ~stream:e.dst_stream ~entity_type:e.dst_type
        ~key:e.dst_key
    in
    let mk status =
      Some
        {
          decision_stream = e.src_stream;
          decision_type = e.src_type;
          decision_key = e.src_key;
          decision_rev = e.src_rev;
          edge_kind = e.edge_kind;
          target_stream = e.dst_stream;
          target_type = e.dst_type;
          target_key = e.dst_key;
          status;
        }
    in
    match e.dst_rev with
    | Some cited_rev -> (
        (* Check first whether the specifically cited revision was retracted. *)
        match
          Hashtbl.find_opt rev_to_lsn
            (e.dst_stream, e.dst_type, e.dst_key, cited_rev)
        with
        | Some cited_lsn when Hashtbl.mem retracted (e.dst_stream, cited_lsn) ->
            mk (Retracted { cited_lsn })
        | _ -> (
            match Hashtbl.find_opt row_tbl target_ck with
            | None -> mk Unavailable
            | Some target_row -> (
                if target_row.rev <> cited_rev then
                  mk (Changed { cited_rev; current_rev = target_row.rev })
                else
                  match target_row.kind with
                  | Frame.Omitted _ -> mk Unavailable
                  | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)))
    | None -> (
        match Hashtbl.find_opt row_tbl target_ck with
        | Some target_row -> (
            match target_row.kind with
            | Frame.Omitted _ -> mk Unavailable
            | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
        | None -> (
            match Hashtbl.find_opt retracted_key_lsn target_ck with
            | Some cited_lsn -> mk (Retracted { cited_lsn })
            | None -> mk Unavailable))
  in
  let evidence_observations =
    edges |> List.filter_map observe_edge |> List.sort compare_observation
  in
  let canonical_hash =
    compute_canonical_hash ~lineage ~projector_version ~retraction_policy
      ~known_at ~valid_at ~rows ~observations:evidence_observations
  in
  {
    lineage;
    projector_version;
    known_at;
    valid_at;
    segments_scanned;
    segments_pruned;
    rows;
    edges;
    evidence_observations;
    canonical_hash;
  }

let reconstruct_at_time ?lineage ?(projector_version = default_projector_version)
    ?(retraction_policy = Reappear_earlier) ~known_at ~valid_at
    (frames : Frame.t list) : snapshot =
  reconstruct_core ?lineage ~projector_version ~retraction_policy ~known_at
    ~valid_at ~segments_scanned:0 ~segments_pruned:0 frames

let reconstruct_segments ?(projector_version = default_projector_version)
    ?(retraction_policy = Reappear_earlier) ~committed_frontier ~known_at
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
  reconstruct_core ~projector_version ~retraction_policy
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

module Ufd_policy = struct
  type action = ufd_action =
    | Retain of string
    | Reconsider of string
    | Supersede of { reason : string }

  let evaluate ~policy (observations : evidence_observation list) :
      (evidence_observation * action) list =
    List.map (fun obs -> (obs, policy obs)) observations

  let strict_reconsider (obs : evidence_observation) : action =
    match obs.status with
    | Changed { cited_rev; current_rev } ->
        Reconsider
          (Printf.sprintf
             "cited evidence %s/%s:%s changed from rev %Ld to rev %Ld"
             obs.target_stream obs.target_type obs.target_key cited_rev
             current_rev)
    | Retracted { cited_lsn } ->
        Supersede
          {
            reason =
              Printf.sprintf "cited evidence %s/%s:%s at LSN %Ld was retracted"
                obs.target_stream obs.target_type obs.target_key cited_lsn;
          }
    | Unavailable ->
        Reconsider
          (Printf.sprintf "cited evidence %s/%s:%s is unavailable"
             obs.target_stream obs.target_type obs.target_key)

  let retain_on_minor_change (obs : evidence_observation) : action =
    match obs.status with
    | Changed { cited_rev; current_rev } ->
        let delta = Int64.abs (Int64.sub current_rev cited_rev) in
        if delta <= 1L then
          Retain
            (Printf.sprintf
               "minor revision delta on %s/%s:%s (%Ld -> %Ld); retaining decision"
               obs.target_stream obs.target_type obs.target_key cited_rev
               current_rev)
        else
          Reconsider
            (Printf.sprintf
               "material revision drift on %s/%s:%s (%Ld -> %Ld); reconsidering"
               obs.target_stream obs.target_type obs.target_key cited_rev
               current_rev)
    | Retracted { cited_lsn } ->
        Reconsider
          (Printf.sprintf "cited evidence %s/%s:%s at LSN %Ld was retracted"
             obs.target_stream obs.target_type obs.target_key cited_lsn)
    | Unavailable ->
        Reconsider
          (Printf.sprintf "cited evidence %s/%s:%s is unavailable"
             obs.target_stream obs.target_type obs.target_key)
end
