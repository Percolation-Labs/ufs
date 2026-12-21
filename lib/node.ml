(* Recollect 6-RPC storage peer: Append, Read, GetKey, Fence, Seal, FetchSegment + Bitcask keydir + SWIM appetite. *)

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
  mutable free_pct : int;
  base_fsync_ms : int;
  segments : (int64, Segment.t) Hashtbl.t;
  keydir : (string, int64 * int64 * int64) Hashtbl.t;
  (* composite_key -> (latest_rev, seg_id, latest_lsn) *)
  lsn_index : (int64, int64 * Frame.t) Hashtbl.t;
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
    keydir = Hashtbl.create 64;
    lsn_index = Hashtbl.create 128;
    lac = 0L;
  }

let set_fault (n : t) (fault : fault) = n.fault <- fault

let appetite (n : t) : appetite =
  match n.fault with
  | Crashed ->
      { node_id = n.id; rack = n.rack; free_pct = n.free_pct; fsync_ms = 9999; score = 0.0; fault = Crashed }
  | Slow_fsync ms ->
      let total = n.base_fsync_ms + ms in
      let score = Float.max 0.02 (float_of_int n.free_pct /. float_of_int (total * 2)) in
      { node_id = n.id; rack = n.rack; free_pct = n.free_pct; fsync_ms = total; score; fault = Slow_fsync ms }
  | Healthy ->
      let score = float_of_int n.free_pct /. float_of_int (n.base_fsync_ms * 100) in
      { node_id = n.id; rack = n.rack; free_pct = n.free_pct; fsync_ms = n.base_fsync_ms; score; fault = Healthy }

let check_live (n : t) : (int, error) result =
  match n.fault with
  | Crashed -> Error (Node_down n.id)
  | Healthy -> Ok n.base_fsync_ms
  | Slow_fsync extra -> Ok (n.base_fsync_ms + extra)

let get_or_open_segment (n : t) ~seg_id ~stream ~epoch : Segment.t =
  match Hashtbl.find_opt n.segments seg_id with
  | Some s -> s
  | None ->
      let s = Segment.create ~id:seg_id ~stream ~epoch in
      Hashtbl.replace n.segments seg_id s;
      s

let index_frame (n : t) ~seg_id (f : Frame.t) =
  let ck = Frame.composite_key ~entity_type:f.entity_type ~key:f.key in
  (match Hashtbl.find_opt n.keydir ck with
  | Some (prev_rev, _, _) when prev_rev > f.rev -> ()
  | _ -> Hashtbl.replace n.keydir ck (f.rev, seg_id, f.lsn));
  Hashtbl.replace n.lsn_index f.lsn (seg_id, f)

(* RPC 1: Append *)
let rpc_append (n : t) ~seg_id ~stream ~epoch ~lac (frame : Frame.t) : (int64 * int, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok latency_ms -> (
      let seg = get_or_open_segment n ~seg_id ~stream ~epoch in
      match Segment.append seg frame with
      | Error se -> Error (Segment_error se)
      | Ok high_lsn ->
          index_frame n ~seg_id frame;
          if lac > n.lac then n.lac <- lac;
          Ok (high_lsn, latency_ms))

let update_lac (n : t) (lac : int64) =
  if n.fault <> Crashed && lac > n.lac then n.lac <- lac

(* RPC 2: Read (never exposes frames beyond LAC) *)
let rpc_read (n : t) ~seg_id ~from_lsn : (Frame.t list * int64, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg ->
          let visible =
            Segment.frames seg
            |> List.filter (fun (f : Frame.t) -> f.lsn >= from_lsn && f.lsn <= n.lac)
          in
          Ok (visible, n.lac))

(* RPC 3: GetKey (O(1) Bitcask keydir lookup) *)
let rpc_get_key (n : t) ~entity_type ~key : (Frame.t option, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      let ck = Frame.composite_key ~entity_type ~key in
      match Hashtbl.find_opt n.keydir ck with
      | None -> Ok None
      | Some (_, _, lsn) -> (
          match Hashtbl.find_opt n.lsn_index lsn with
          | None -> Ok None
          | Some (_, f) when f.lsn <= n.lac -> Ok (Some f)
          | Some _ -> Ok None))

(* O(k) entity history walk using prev_key_lsn backward pointers *)
let history_walk (n : t) ~entity_type ~key ~limit : (Frame.t list, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      let ck = Frame.composite_key ~entity_type ~key in
      match Hashtbl.find_opt n.keydir ck with
      | None -> Ok []
      | Some (_, _, head_lsn) ->
          let rec walk acc remaining = function
            | None -> List.rev acc
            | Some _ when remaining <= 0 -> List.rev acc
            | Some lsn -> (
                match Hashtbl.find_opt n.lsn_index lsn with
                | None -> List.rev acc
                | Some (_, f) -> walk (f :: acc) (remaining - 1) f.prev_key_lsn)
          in
          Ok (walk [] limit (Some head_lsn)))

(* RPC 4: Fence *)
let rpc_fence (n : t) ~seg_id ~epoch : (int64, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg -> (
          match Segment.fence seg ~epoch with
          | Error se -> Error (Segment_error se)
          | Ok last_lsn -> Ok last_lsn))

(* RPC 5: Seal *)
let rpc_seal (n : t) ~seg_id ~epoch : (Segment.trailer, error) result =
  match check_live n with
  | Error e -> Error e
  | Ok _ -> (
      match Hashtbl.find_opt n.segments seg_id with
      | None -> Error (Segment_not_found seg_id)
      | Some seg -> (
          match Segment.seal seg ~epoch with
          | Error se -> Error (Segment_error se)
          | Ok tr ->
              if tr.last_lsn > n.lac then n.lac <- tr.last_lsn;
              Ok tr))

(* RPC 6: FetchSegment (immutable sealed segment transfer with digest check) *)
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
      | Ok verified ->
          Hashtbl.replace n.segments verified.id verified;
          List.iter (index_frame n ~seg_id:verified.id) (Segment.frames verified);
          (match verified.state with
          | Segment.Sealed tr ->
              if tr.last_lsn > n.lac then n.lac <- tr.last_lsn;
              Ok tr
          | _ -> Error (Segment_error (Segment.Not_sealed verified.id))))

let has_segment (n : t) (seg_id : int64) : bool = Hashtbl.mem n.segments seg_id

let all_segments (n : t) : Segment.t list =
  Hashtbl.fold (fun _ seg acc -> seg :: acc) n.segments []
  |> List.sort (fun (a : Segment.t) (b : Segment.t) -> Int64.compare a.id b.id)
