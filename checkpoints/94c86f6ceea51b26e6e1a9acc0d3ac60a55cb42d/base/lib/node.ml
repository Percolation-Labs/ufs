(* Recollect storage peer: Append, Read, GetKey, Fence, Seal, FetchSegment +
   committed-only Bitcask keydir + SWIM appetite. *)

type fault =
  | Healthy
  | Slow_fsync of int
  | Crashed

type error =
  | Node_down of string
  | Segment_not_found of int64
  | Segment_error of Segment.error

type appetite = {
  node_id : string;
  rack : string;
  free_pct : int;
  fsync_ms : int;
  score : float;
  fault : fault;
}

type t = {
  id : string;
  rack : string;
  mutable fault : fault;
  free_pct : int;
  base_fsync_ms : int;
  segments : (int64, Segment.t) Hashtbl.t;
  seg_committed_lsn : (int64, int64) Hashtbl.t;
  (* seg_id -> highest committed LSN confirmed for that segment *)
  stream_min_epoch : (string, int64) Hashtbl.t;
  (* stream -> highest epoch observed on this node *)
  committed_keydir : (string, int64 * int64 * int64) Hashtbl.t;
  (* composite_key -> (latest_committed_rev, seg_id, latest_committed_lsn) *)
  committed_lsn_index : (int64, int64 * Frame.t) Hashtbl.t;
  (* lsn -> (seg_id, committed_frame) *)
  mutable lac : int64;
}

let create ~id ~rack ?(free_pct = 90) ?(base_fsync_ms = 1) () : t =
  {
    id;
    rack;
    fault = Healthy;
    free_pct;
    base_fsync_ms;
    segments = Hashtbl.create 16;
    seg_committed_lsn = Hashtbl.create 16;
    stream_min_epoch = Hashtbl.create 8;
    committed_keydir = Hashtbl.create 64;
    committed_lsn_index = Hashtbl.create 128;
    lac = 0L;
  }

let id (n : t) : string = n.id
let rack (n : t) : string = n.rack
let fault (n : t) : fault = n.fault
let free_pct (n : t) : int = n.free_pct
let lac (n : t) : int64 = n.lac
let set_fault (n : t) (fault : fault) = n.fault <- fault

let appetite (n : t) : appetite =
  match n.fault with
  | Crashed ->
      {
        node_id = n.id;
        rack = n.rack;
        free_pct = n.free_pct;
        fsync_ms = 9999;
        score = 0.0;
        fault = Crashed;
      }
  | Slow_fsync ms ->
      let total = n.base_fsync_ms + ms in
      let score = Float.max 0.02 (float_of_int n.free_pct /. float_of_int (total * 2)) in
      {
        node_id = n.id;
        rack = n.rack;
        free_pct = n.free_pct;
        fsync_ms = total;
        score;
        fault = Slow_fsync ms;
      }
  | Healthy ->
      let score = float_of_int n.free_pct /. float_of_int (n.base_fsync_ms * 100) in
      {
        node_id = n.id;
        rack = n.rack;
        free_pct = n.free_pct;
        fsync_ms = n.base_fsync_ms;
        score;
        fault = Healthy;
      }

let check_live (n : t) : (int, error) result =
  match n.fault with
  | Crashed -> Error (Node_down n.id)
  | Healthy -> Ok n.base_fsync_ms
  | Slow_fsync extra -> Ok (n.base_fsync_ms + extra)

let note_stream_epoch (n : t) ~stream ~epoch =
  match Hashtbl.find_opt n.stream_min_epoch stream with
  | Some prev when prev >= epoch -> ()
  | _ -> Hashtbl.replace n.stream_min_epoch stream epoch

let get_or_open_segment (n : t) ~seg_id ~stream ~epoch : (Segment.t, error) result =
  match Hashtbl.find_opt n.segments seg_id with
  | Some s -> Ok s
  | None -> (
      match Hashtbl.find_opt n.stream_min_epoch stream with
      | Some min_ep when epoch < min_ep ->
          Error (Segment_error (Segment.Stale_epoch { expected = min_ep; got = epoch }))
      | _ ->
          let s = Segment.create ~id:seg_id ~stream ~epoch in
          Hashtbl.replace n.segments seg_id s;
          note_stream_epoch n ~stream ~epoch;
          Ok s)

let index_committed_frame (n : t) ~seg_id (f : Frame.t) =
  let ck = Frame.composite_key ~stream:f.stream ~entity_type:f.entity_type ~key:f.key in
  (match Hashtbl.find_opt n.committed_keydir ck with
  | Some (prev_rev, _, prev_lsn)
    when prev_rev > f.rev || (prev_rev = f.rev && prev_lsn >= f.lsn) -> ()
  | _ -> Hashtbl.replace n.committed_keydir ck (f.rev, seg_id, f.lsn));
  Hashtbl.replace n.committed_lsn_index f.lsn (seg_id, f);
  if f.lsn > n.lac then n.lac <- f.lsn

let segment_committed_lsn (n : t) ~(seg_id : int64) : int64 =
  match Hashtbl.find_opt n.seg_committed_lsn seg_id with
  | None -> 0L
  | Some lsn -> lsn

(* Promote frames in seg_id with lsn <= up_to_lsn into committed_keydir & committed_lsn_index.
   NEVER touches frames with lsn > up_to_lsn. *)
let commit_segment_up_to (n : t) ~seg_id ~up_to_lsn =
  if up_to_lsn > 0L then
    match Hashtbl.find_opt n.segments seg_id with
    | None -> ()
    | Some seg ->
        let prev_committed = segment_committed_lsn n ~seg_id in
        let effective = Int64.max prev_committed up_to_lsn in
        Hashtbl.replace n.seg_committed_lsn seg_id effective;
        let to_commit = Segment.committed_frames seg ~up_to_lsn:effective in
        List.iter
          (fun (f : Frame.t) ->
            if not (Hashtbl.mem n.committed_lsn_index f.lsn) then
              index_committed_frame n ~seg_id f)
          to_commit;
        let max_present =
          match List.rev to_commit with
          | [] -> 0L
          | last :: _ -> last.lsn
        in
        if max_present > n.lac then n.lac <- max_present

(* RPC 1: Append — never updates committed_keydir for uncommitted frames! *)
let rpc_append (n : t) ~seg_id ~stream ~epoch ~lac (frame : Frame.t) : (int64 * int, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok latency_ms -> (
      match get_or_open_segment n ~seg_id ~stream ~epoch with
      | Error e -> Error e
      | Ok seg -> (
          match Segment.append seg frame with
          | Error se -> Error (Segment_error se)
          | Ok high_lsn ->
              note_stream_epoch n ~stream ~epoch;
              (* Piggybacked LAC only commits frames <= lac in this segment, NEVER the
                 newly appended frame if frame.lsn > lac. *)
              if lac > 0L then commit_segment_up_to n ~seg_id ~up_to_lsn:lac;
              Ok (high_lsn, latency_ms)))

let advance_lac (n : t) ~seg_id ~lac =
  if n.fault <> Crashed && lac > 0L then
    commit_segment_up_to n ~seg_id ~up_to_lsn:lac

(* RPC 2: Read — never exposes frames beyond this segment's committed frontier. *)
let rpc_read (n : t) ~seg_id ~from_lsn : (Frame.t list * int64, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg ->
          let committed_up_to = segment_committed_lsn n ~seg_id in
          let visible =
            Segment.committed_frames seg ~up_to_lsn:committed_up_to
            |> List.filter (fun (f : Frame.t) -> f.lsn >= from_lsn)
          in
          Ok (visible, committed_up_to))

(* RPC 3: GetKey — O(1) lookup against committed_keydir only. *)
let rpc_get_key ?(stream = "default") ~entity_type ~key (n : t) : (Frame.t option, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      let ck = Frame.composite_key ~stream ~entity_type ~key in
      match Hashtbl.find_opt n.committed_keydir ck with
      | None -> Ok None
      | Some (_, _, lsn) -> (
          match Hashtbl.find_opt n.committed_lsn_index lsn with
          | None -> Ok None
          | Some (_, f) -> Ok (Some f)))

(* O(k) entity history walk using committed prev_key_lsn backward pointers only. *)
let history_walk ?(stream = "default") ~entity_type ~key ~limit (n : t) :
    (Frame.t list, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      let ck = Frame.composite_key ~stream ~entity_type ~key in
      match Hashtbl.find_opt n.committed_keydir ck with
      | None -> Ok []
      | Some (_, _, head_lsn) ->
          let rec walk acc remaining = function
            | None -> List.rev acc
            | Some _ when remaining <= 0 -> List.rev acc
            | Some lsn -> (
                match Hashtbl.find_opt n.committed_lsn_index lsn with
                | None -> List.rev acc
                | Some (_, f) -> walk (f :: acc) (remaining - 1) f.prev_key_lsn)
          in
          Ok (walk [] limit (Some head_lsn)))

(* RPC 4: Fence *)
let rpc_fence ?(stream = "default") ~seg_id ~epoch (n : t) : (int64, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      let seg =
        match Hashtbl.find_opt n.segments seg_id with
        | Some s -> s
        | None ->
            let s = Segment.create ~id:seg_id ~stream ~epoch in
            Hashtbl.replace n.segments seg_id s;
            s
      in
      match Segment.fence seg ~epoch with
      | Error se -> Error (Segment_error se)
      | Ok last_lsn ->
          note_stream_epoch n ~stream:(Segment.stream seg) ~epoch;
          Ok last_lsn)

(* RPC 5: Seal — trims any uncommitted tail beyond committed_lsn before sealing. *)
let rpc_seal (n : t) ~seg_id ~epoch ~committed_lsn : (Segment.trailer, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg -> (
          match Segment.seal_up_to seg ~epoch ~committed_lsn with
          | Error se -> Error (Segment_error se)
          | Ok tr ->
              if tr.last_lsn > 0L then
                commit_segment_up_to n ~seg_id ~up_to_lsn:tr.last_lsn;
              Ok tr))

(* RPC 6: FetchSegment — verified clone of an immutable sealed segment. *)
let rpc_fetch_segment (n : t) ~seg_id : (Segment.t, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg -> (
          match Segment.clone_sealed seg with
          | Error se -> Error (Segment_error se)
          | Ok copy -> Ok copy))

let install_repaired_segment (n : t) (seg : Segment.t) : (Segment.trailer, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Segment.clone_sealed seg with
      | Error se -> Error (Segment_error se)
      | Ok verified -> (
          let seg_id = Segment.id verified in
          match Segment.trailer_opt verified with
          | None -> Error (Segment_error (Segment.Not_sealed seg_id))
          | Some tr ->
              Hashtbl.replace n.segments seg_id verified;
              Hashtbl.replace n.seg_committed_lsn seg_id tr.last_lsn;
              List.iter (index_committed_frame n ~seg_id) (Segment.frames verified);
              Ok tr))

let has_segment (n : t) (seg_id : int64) : bool = Hashtbl.mem n.segments seg_id
let segment_opt (n : t) (seg_id : int64) : Segment.t option = Hashtbl.find_opt n.segments seg_id

let all_segments (n : t) : Segment.t list =
  Hashtbl.fold (fun _ seg acc -> seg :: acc) n.segments []
  |> List.sort (fun a b -> Int64.compare (Segment.id a) (Segment.id b))

let committed_segments (n : t) : Segment.t list =
  all_segments n
  |> List.filter_map (fun seg ->
         let seg_id = Segment.id seg in
         let up_to = segment_committed_lsn n ~seg_id in
         if Segment.is_sealed seg then
           Some (Segment.snapshot_committed seg ~up_to_lsn:up_to)
         else if up_to > 0L then
           let snap = Segment.snapshot_committed seg ~up_to_lsn:up_to in
           if Segment.frames snap = [] then None else Some snap
         else None)

let string_of_error = function
  | Node_down id -> "node_down:" ^ id
  | Segment_not_found id -> Printf.sprintf "seg_not_found:%Ld" id
  | Segment_error se -> Segment.string_of_error se
