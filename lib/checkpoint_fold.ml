(* Checkpoint-accelerated incremental bitemporal fold, retention coverage, and
   NDJSON relational export. *)

type coverage =
  | Complete
  | Limited of { reason : string; min_retained_lsn : int64 }

type retention_policy = {
  min_retained_lsn : int64;
  omitted_lsns : int64 list;
}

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

let key_retraction_info (store : Disk_store.t) ~retraction_policy ~known_at
    ~valid_at ~stream ~entity_type ~key =
  let frames =
    Disk_store.key_frames store ~entity_type ~key
    |> List.filter (fun (f : Frame.t) -> f.stream = stream && f.lsn <= known_at)
    |> List.sort compare_frame_order
    |> dedup_sorted_frames
  in
  let retracted : (int64, unit) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn
        when Frame.is_valid_at ~valid_at f && not (Hashtbl.mem retracted f.lsn) ->
          Hashtbl.replace retracted target_lsn ()
      | Frame.Live | Frame.Tombstone | Frame.Retract _ | Frame.Omitted _ -> ())
    (List.rev frames);
  let rev_to_lsn : (int64, int64) Hashtbl.t = Hashtbl.create 8 in
  let retracted_key_lsn = ref None in
  List.iter
    (fun (f : Frame.t) ->
      (match f.kind with
      | Frame.Live | Frame.Omitted _ -> Hashtbl.replace rev_to_lsn f.rev f.lsn
      | Frame.Tombstone | Frame.Retract _ -> ());
      if Frame.is_valid_at ~valid_at f then
        let is_retracted = Hashtbl.mem retracted f.lsn in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier when is_retracted -> ()
            | Reconstruct.Reappear_earlier | Reconstruct.Suppress ->
                retracted_key_lsn := None)
        | Frame.Live | Frame.Omitted _ ->
            retracted_key_lsn := if is_retracted then Some f.lsn else None)
    frames;
  (rev_to_lsn, retracted, !retracted_key_lsn)

let observe_edges ~store ~retraction_policy ~known_at ~valid_at row_tbl rows =
  let edges =
    List.concat_map
      (fun (r : Reconstruct.rel_row) ->
        List.map
          (fun (e : Frame.ref_edge) ->
            {
              Reconstruct.src_stream = r.stream;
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
      rows
  in
  let key_info_cache = Hashtbl.create 16 in
  let get_key_info ~stream ~entity_type ~key =
    let k = (stream, entity_type, key) in
    match Hashtbl.find_opt key_info_cache k with
    | Some info -> info
    | None ->
        let info =
          key_retraction_info store ~retraction_policy ~known_at ~valid_at
            ~stream ~entity_type ~key
        in
        Hashtbl.replace key_info_cache k info;
        info
  in
  let observe_edge (e : Reconstruct.graph_edge) =
    let target_ck =
      Frame.composite_key ~stream:e.dst_stream ~entity_type:e.dst_type
        ~key:e.dst_key
    in
    let mk status =
      Some
        {
          Reconstruct.source_stream = e.src_stream;
          source_type = e.src_type;
          source_key = e.src_key;
          source_rev = e.src_rev;
          edge_kind = e.edge_kind;
          target_stream = e.dst_stream;
          target_type = e.dst_type;
          target_key = e.dst_key;
          status;
        }
    in
    if e.dst_stream <> e.src_stream then mk Reconstruct.Outside_coverage
    else
      match e.dst_rev with
      | Some cited_rev -> (
          match Hashtbl.find_opt row_tbl target_ck with
          | Some (t : Reconstruct.rel_row) when t.rev = cited_rev -> (
              match t.kind with
              | Frame.Omitted _ -> mk Reconstruct.Unavailable
              | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
          | opt_target -> (
              let rev_to_lsn, retracted, _ =
                get_key_info ~stream:e.dst_stream ~entity_type:e.dst_type
                  ~key:e.dst_key
              in
              match Hashtbl.find_opt rev_to_lsn cited_rev with
              | Some cited_lsn when Hashtbl.mem retracted cited_lsn ->
                  mk (Reconstruct.Retracted { cited_lsn })
              | _ -> (
                  match opt_target with
                  | None -> mk Reconstruct.Unavailable
                  | Some t ->
                      mk (Reconstruct.Changed { cited_rev; current_rev = t.rev }))))
      | None -> (
          match Hashtbl.find_opt row_tbl target_ck with
          | Some (t : Reconstruct.rel_row) -> (
              match t.kind with
              | Frame.Omitted _ -> mk Reconstruct.Unavailable
              | Frame.Live | Frame.Tombstone | Frame.Retract _ -> None)
          | None -> (
              let _, _, retracted_key_lsn =
                get_key_info ~stream:e.dst_stream ~entity_type:e.dst_type
                  ~key:e.dst_key
              in
              match retracted_key_lsn with
              | Some cited_lsn -> mk (Reconstruct.Retracted { cited_lsn })
              | None -> mk Reconstruct.Unavailable))
  in
  List.filter_map observe_edge edges

let reconstruct_from_checkpoint (ckpt : Checkpoint_codec.checkpoint)
    (delta : Frame.t list) ~(store : Disk_store.t) ~retraction_policy ~known_at
    ~valid_at : Reconstruct.snapshot =
  let sorted_delta =
    delta |> List.sort compare_frame_order |> dedup_sorted_frames
  in
  let delta_retracted : (string * int64, unit) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun (f : Frame.t) ->
      match f.kind with
      | Frame.Retract target_lsn
        when Frame.is_valid_at ~valid_at f
             && not (Hashtbl.mem delta_retracted (f.stream, f.lsn)) ->
          Hashtbl.replace delta_retracted (f.stream, target_lsn) ()
      | Frame.Live | Frame.Tombstone | Frame.Retract _ | Frame.Omitted _ -> ())
    (List.rev sorted_delta);
  let row_tbl = Hashtbl.create (max 16 (List.length ckpt.rows * 2)) in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      let ck = Frame.composite_key ~stream:r.stream ~entity_type:r.entity_type ~key:r.key in
      Hashtbl.replace row_tbl ck r)
    ckpt.rows;
  List.iter
    (fun (f : Frame.t) ->
      if Frame.is_valid_at ~valid_at f then
        let ck = Frame.composite_key ~stream:f.stream ~entity_type:f.entity_type ~key:f.key in
        let is_retracted = Hashtbl.mem delta_retracted (f.stream, f.lsn) in
        match f.kind with
        | Frame.Retract _ -> ()
        | Frame.Tombstone -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier when is_retracted -> ()
            | Reconstruct.Reappear_earlier | Reconstruct.Suppress ->
                Hashtbl.remove row_tbl ck)
        | Frame.Live | Frame.Omitted _ -> (
            match retraction_policy with
            | Reconstruct.Reappear_earlier ->
                if not is_retracted then Hashtbl.replace row_tbl ck (Reconstruct.row_of_frame f)
            | Reconstruct.Suppress ->
                if is_retracted then Hashtbl.remove row_tbl ck
                else Hashtbl.replace row_tbl ck (Reconstruct.row_of_frame f)))
    sorted_delta;
  let rows = Hashtbl.fold (fun _ r acc -> r :: acc) row_tbl [] in
  let observations =
    observe_edges ~store ~retraction_policy ~known_at ~valid_at row_tbl rows
  in
  Reconstruct.assemble ~lineage:ckpt.lineage ~stream:ckpt.stream
    ~retraction_policy ~known_at ~valid_at ~segments_scanned:0
    ~segments_pruned:0 rows observations

let compute_coverage ?retention ~known_at (store : Disk_store.t) : coverage =
  let min_retained_lsn = Option.fold ~none:0L ~some:(fun r -> r.min_retained_lsn) retention in
  let omitted_lsns = Option.fold ~none:[] ~some:(fun r -> r.omitted_lsns) retention in
  match retention with
  | Some r when known_at < r.min_retained_lsn ->
      Limited
        {
          reason = Printf.sprintf "requested known_at (%Ld) precedes min_retained_lsn (%Ld)" known_at r.min_retained_lsn;
          min_retained_lsn = r.min_retained_lsn;
        }
  | _ -> (
      match List.find_opt (fun lsn -> lsn <= known_at) omitted_lsns with
      | Some lsn ->
          Limited
            {
              reason = Printf.sprintf "lsn %Ld is omitted by retention policy at known_at %Ld" lsn known_at;
              min_retained_lsn;
            }
      | None -> (
          let omitted_frame =
            List.find_opt
              (fun (f : Frame.t) ->
                f.lsn <= known_at
                && match f.kind with Frame.Omitted _ -> true | _ -> false)
              (Disk_store.committed_frames store)
          in
          match omitted_frame with
          | Some f ->
              let detail =
                match f.kind with Frame.Omitted { reason; _ } -> reason | _ -> ""
              in
              Limited
                {
                  reason = Printf.sprintf "frame at lsn %Ld is omitted (%s)" f.lsn detail;
                  min_retained_lsn;
                }
          | None -> Complete))

let delta_retracts_pre_checkpoint ~cursor_lsn (delta : Frame.t list) : bool =
  List.exists
    (fun (f : Frame.t) ->
      match f.kind with Frame.Retract target_lsn -> target_lsn <= cursor_lsn | _ -> false)
    delta

let add_opt_i64 buf = function
  | None -> Buffer.add_string buf "null"
  | Some v -> Buffer.add_string buf (Int64.to_string v)

let jstr s = Http_json.json_to_string (Http_json.JString s)

let add_ref_edge_json buf (e : Frame.ref_edge) =
  Printf.bprintf buf
    "{\"edge_kind\":%s,\"target_stream\":%s,\"target_type\":%s,\"target_key\":%s,\"target_rev\":"
    (jstr e.edge_kind) (jstr e.target_stream) (jstr e.target_type) (jstr e.target_key);
  add_opt_i64 buf e.target_rev;
  Buffer.add_char buf '}'

let kind_label = function
  | Frame.Live -> "live"
  | Frame.Tombstone -> "tombstone"
  | Frame.Retract _ -> "retract"
  | Frame.Omitted _ -> "omitted"

let export_ndjson (snap : Reconstruct.snapshot) : string =
  let buf = Buffer.create (max 256 (List.length snap.rows * 192)) in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      Printf.bprintf buf
        "{\"lineage\":%s,\"projector_version\":%s,\"known_at\":%Ld,\"valid_at\":%Ld,\"stream\":%s,\"entity_type\":%s,\"key\":%s,\"epoch\":%Ld,\"rev\":%Ld,\"lsn\":%Ld,\"valid_from_ms\":%Ld,\"valid_to_ms\":"
        (jstr snap.lineage) (jstr snap.projector_version)
        snap.known_at snap.valid_at (jstr r.stream)
        (jstr r.entity_type) (jstr r.key) r.epoch r.rev r.lsn
        r.valid_from_ms;
      add_opt_i64 buf r.valid_to_ms;
      Printf.bprintf buf ",\"kind\":%s,\"payload\":%s,\"refs_count\":%d,\"refs\":["
        (jstr (kind_label r.kind)) (jstr r.payload)
        (List.length r.refs);
      List.iteri
        (fun idx e ->
          if idx > 0 then Buffer.add_char buf ',';
          add_ref_edge_json buf e)
        r.refs;
      Printf.bprintf buf "],\"canonical_hash\":%s}\n" (jstr snap.canonical_hash))
    snap.rows;
  Buffer.contents buf
