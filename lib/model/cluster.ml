(* Embedded metadata CAS ring + E=3/Qw=3/Qa=2 quorum coordinator with 3-way commit
   outcomes, durable request_id deduplication, tainted-segment fence/roll, and
   authoritative sealed-extent repair. *)

module Meta_ring = struct
  type cas_error =
    | Conflict
    | No_quorum

  type entry = {
    version : int;
    value : string;
  }

  type t = {
    voters : Node.t list;
    store : (string, entry) Hashtbl.t;
  }

  let create voters = { voters; store = Hashtbl.create 32 }

  let live_voters (m : t) : int =
    List.fold_left
      (fun acc (n : Node.t) -> if Node.fault n = Node.Crashed then acc else acc + 1)
      0 m.voters

  let has_quorum (m : t) : bool = live_voters m >= (List.length m.voters / 2) + 1

  let get (m : t) ~key : (string * int) option =
    if not (has_quorum m) then None
    else
      match Hashtbl.find_opt m.store key with
      | None -> None
      | Some e -> Some (e.value, e.version)

  let cas (m : t) ~key ~expect ~value : (int, cas_error) result =
    if not (has_quorum m) then Error No_quorum
    else
      match (Hashtbl.find_opt m.store key, expect) with
      | None, None ->
          Hashtbl.replace m.store key { version = 1; value };
          Ok 1
      | Some e, Some exp when e.version = exp ->
          let next_v = e.version + 1 in
          Hashtbl.replace m.store key { version = next_v; value };
          Ok next_v
      | _ -> Error Conflict

  let list (m : t) ~prefix : (string * string * int) list =
    let plen = String.length prefix in
    Hashtbl.fold
      (fun k e acc ->
        if String.length k >= plen && String.sub k 0 plen = prefix then (k, e.value, e.version) :: acc
        else acc)
      m.store []
    |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
end

type error =
  | Quorum_not_reached of { required : int; acked : int; errors : string list }
  | Metadata_error of Meta_ring.cas_error
  | No_healthy_source of int64
  | Repair_failed of Node.error

type commit_receipt = {
  lineage : string;
  stream : string;
  segment_id : int64;
  epoch : int64;
  lsn : int64;
  rev : int64;
  lac : int64;
  request_id : string;
  acked_nodes : string list;
  effective_latency_ms : int;
}

type append_outcome =
  | Committed of commit_receipt
  | Rejected of string
  | Unresolved of { request_id : string; lsn : int64; reason : string }

type retry_entry = {
  payload_digest : string;
  outcome : append_outcome;
}

type t = {
  lineage : string;
  stream : string;
  qa : int;
  all_nodes : Node.t list;
  meta : Meta_ring.t;
  mutable ensemble : Node.t list;
  mutable active_seg_id : int64;
  mutable current_epoch : int64;
  mutable next_lsn : int64;
  mutable lac : int64;
  mutable active_seg_committed_lsn : int64;
  mutable seg_last_crc : int32;
  mutable tainted : bool;
  mutable next_req_seq : int64;
  key_heads : (string, int64 * int64) Hashtbl.t;
  (* composite_key -> (latest_committed_rev, latest_committed_lsn) *)
  retry_table : (string, retry_entry) Hashtbl.t;
  (* request_id -> (payload_digest, outcome) *)
  sealed_catalog : (int64, Segment.trailer * string list) Hashtbl.t;
}

let string_of_cas_error = function
  | Meta_ring.Conflict -> "meta_cas_conflict"
  | Meta_ring.No_quorum -> "meta_no_quorum"

let string_of_error = function
  | Quorum_not_reached { required; acked; errors } ->
      Printf.sprintf "quorum_not_reached(required=%d,acked=%d,errors=[%s])" required acked
        (String.concat "; " errors)
  | Metadata_error e -> "metadata_error:" ^ string_of_cas_error e
  | No_healthy_source seg_id -> Printf.sprintf "no_healthy_source:%Ld" seg_id
  | Repair_failed e -> "repair_failed:" ^ Node.string_of_error e

let node_ids nodes = List.map Node.id nodes

let meta_put_best_effort (m : Meta_ring.t) ~key ~value =
  let expect = match Meta_ring.get m ~key with None -> None | Some (_, v) -> Some v in
  ignore (Meta_ring.cas m ~key ~expect ~value)

let bootstrap ?(lineage = "lineage-1") ?(qa = 2) ~stream ~voters ~standby () : t =
  let meta = Meta_ring.create voters in
  let ensemble_str = String.concat "," (node_ids voters) in
  ignore
    (Meta_ring.cas meta ~key:("streams/" ^ stream) ~expect:None
       ~value:(Printf.sprintf "lineage=%s;epoch=1;seg=1;ens=%s" lineage ensemble_str));
  ignore
    (Meta_ring.cas meta ~key:("frontier/" ^ stream) ~expect:None ~value:"0");
  {
    lineage;
    stream;
    qa;
    all_nodes = voters @ standby;
    meta;
    ensemble = voters;
    active_seg_id = 1L;
    current_epoch = 1L;
    next_lsn = 1L;
    lac = 0L;
    active_seg_committed_lsn = 0L;
    seg_last_crc = 0l;
    tainted = false;
    next_req_seq = 1L;
    key_heads = Hashtbl.create 64;
    retry_table = Hashtbl.create 128;
    sealed_catalog = Hashtbl.create 16;
  }

let committed_frontier (c : t) : int64 = c.lac
let lineage (c : t) : string = c.lineage
let stream (c : t) : string = c.stream
let current_epoch (c : t) : int64 = c.current_epoch
let active_segment_id (c : t) : int64 = c.active_seg_id
let is_tainted (c : t) : bool = c.tainted
let nodes (c : t) : Node.t list = c.all_nodes
let ensemble (c : t) : Node.t list = c.ensemble
let ensemble_ids (c : t) : string list = node_ids c.ensemble

let pick_hungriest_ensemble (c : t) ~size : Node.t list =
  let target = min size (List.length c.all_nodes) in
  c.all_nodes
  |> List.map (fun n -> (n, (Node.appetite n).score))
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
  |> List.filteri (fun i _ -> i < target)
  |> List.map fst

(* Quorum Fence + Seal old segment up to committed frontier (trimming any uncommitted tail)
   + CAS ensemble swap to hungriest peers + open next epoch/segment. *)
let fence_seal_and_roll (c : t) : (Segment.trailer * int64 * string list, error) result =
  let old_seg = c.active_seg_id in
  let old_epoch = c.current_epoch in
  let committed_lsn = c.active_seg_committed_lsn in
  let fenced = ref 0 in
  let errs = ref [] in
  List.iter
    (fun (n : Node.t) ->
      match Node.rpc_fence n ~stream:c.stream ~seg_id:old_seg ~epoch:old_epoch with
      | Ok _ -> incr fenced
      | Error e -> errs := Node.string_of_error e :: !errs)
    c.ensemble;
  if !fenced < c.qa then
    Error (Quorum_not_reached { required = c.qa; acked = !fenced; errors = List.rev !errs })
  else
    let sealed_results = ref [] in
    List.iter
      (fun (n : Node.t) ->
        match Node.rpc_seal n ~seg_id:old_seg ~epoch:old_epoch ~committed_lsn with
        | Ok tr -> sealed_results := (Node.id n, tr) :: !sealed_results
        | Error _ -> ())
      c.ensemble;
    (* Pick the authoritative trailer with the highest committed last_lsn (<= committed_lsn). *)
    let auth_opt =
      List.fold_left
        (fun acc (_, (tr : Segment.trailer)) ->
          match acc with
          | None -> Some tr
          | Some (best : Segment.trailer) ->
              if tr.last_lsn > best.last_lsn then Some tr else Some best)
        None !sealed_results
    in
    match auth_opt with
    | None -> Error (No_healthy_source old_seg)
    | Some auth_tr -> (
        if committed_lsn > 0L && auth_tr.last_lsn < committed_lsn then
          Error (No_healthy_source old_seg)
        else
          let holders =
            !sealed_results
            |> List.filter_map (fun (nid, (tr : Segment.trailer)) ->
                   if tr.digest_hex = auth_tr.digest_hex then Some nid else None)
            |> List.rev
          in
          let new_epoch = Int64.add old_epoch 1L in
          let new_seg = Int64.add old_seg 1L in
          let new_ens = pick_hungriest_ensemble c ~size:3 in
          let key = "streams/" ^ c.stream in
          let expect = match Meta_ring.get c.meta ~key with None -> None | Some (_, v) -> Some v in
          let value =
            Printf.sprintf "lineage=%s;epoch=%Ld;seg=%Ld;ens=%s" c.lineage new_epoch new_seg
              (String.concat "," (node_ids new_ens))
          in
          match Meta_ring.cas c.meta ~key ~expect ~value with
          | Error me -> Error (Metadata_error me)
          | Ok _ ->
              Hashtbl.replace c.sealed_catalog old_seg (auth_tr, holders);
              c.current_epoch <- new_epoch;
              c.active_seg_id <- new_seg;
              c.ensemble <- new_ens;
              c.active_seg_committed_lsn <- 0L;
              c.seg_last_crc <- 0l;
              c.tainted <- false;
              Ok (auth_tr, new_seg, node_ids new_ens))

let fresh_request_id (c : t) : string =
  let seq = c.next_req_seq in
  c.next_req_seq <- Int64.add seq 1L;
  Printf.sprintf "%s:%s:req-%Ld" c.lineage c.stream seq

let quorum_append (c : t) ?request_id ~commit_ts_ms ~valid_from_ms ?valid_to_ms ~entity_type ~key
    ?(kind = Frame.Live) ?(schema = "") ?(author = "") ?(basis = []) ?(refs = []) payload :
    append_outcome =
  let req_id =
    match request_id with
    | Some id when String.length id > 0 -> id
    | _ -> fresh_request_id c
  in
  let digest =
    Frame.payload_digest ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author
      ~basis ~refs ~payload
  in
  (* Step 1: Check durable retry table for request_id deduplication and conflict detection. *)
  let is_unresolved_retry =
    match Hashtbl.find_opt c.retry_table req_id with
    | None -> `Fresh
    | Some entry ->
        if entry.payload_digest <> digest then `Conflict
        else
          match entry.outcome with
          | Committed receipt -> `Already_committed receipt
          | Rejected msg -> `Already_rejected msg
          | Unresolved { request_id = prev_req; lsn = prev_lsn; _ } ->
              `Retry_unresolved (prev_req, prev_lsn)
  in
  match is_unresolved_retry with
  | `Conflict -> Rejected "request_id payload conflict"
  | `Already_committed receipt -> Committed receipt
  | `Already_rejected msg -> Rejected msg
  | (`Fresh | `Retry_unresolved _) as retry_mode -> (
      (* Step 2: If the active open segment was tainted by an earlier partial write,
         MUST fence, seal up to committed frontier, and roll to a new epoch & segment
         before accepting any write. *)
      let roll_ok =
        if not c.tainted then Ok ()
        else
          match fence_seal_and_roll c with
          | Ok _ -> Ok ()
          | Error e -> Error e
      in
      match roll_ok with
      | Error e -> (
          let reason = "open segment tainted; fence/roll failed: " ^ string_of_error e in
          match retry_mode with
          | `Retry_unresolved (prev_req, prev_lsn) ->
              let outcome = Unresolved { request_id = prev_req; lsn = prev_lsn; reason } in
              Hashtbl.replace c.retry_table req_id { payload_digest = digest; outcome };
              outcome
          | `Fresh -> Rejected reason)
      | Ok () ->
          let ck = Frame.composite_key ~stream:c.stream ~entity_type ~key in
          let prev_key_lsn, rev =
            match Hashtbl.find_opt c.key_heads ck with
            | None -> (None, 1L)
            | Some (prev_rev, prev_lsn) -> (Some prev_lsn, Int64.add prev_rev 1L)
          in
          let lsn = c.next_lsn in
          let frame =
            Frame.make ~lineage:c.lineage ~stream:c.stream ~epoch:c.current_epoch ~lsn
              ~request_id:req_id ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms ?valid_to_ms
              ~entity_type ~key ~kind ~schema ~author ~basis ~refs ~prev_frame_crc:c.seg_last_crc
              payload
          in
          let acks = ref [] in
          let errs = ref [] in
          List.iter
            (fun (n : Node.t) ->
              match
                Node.rpc_append n ~seg_id:c.active_seg_id ~stream:c.stream ~epoch:c.current_epoch
                  ~lac:c.active_seg_committed_lsn frame
              with
              | Ok (_, lat_ms) -> acks := (Node.id n, lat_ms) :: !acks
              | Error e -> errs := Node.string_of_error e :: !errs)
            c.ensemble;
          let acked_count = List.length !acks in
          if acked_count = 0 then (
            let outcome = Rejected "no replica accepted append" in
            Hashtbl.replace c.retry_table req_id { payload_digest = digest; outcome };
            outcome)
          else if acked_count < c.qa then (
            (* Partial write (0 < acked < qa):
               - Never advance lac or key_heads.
               - Mark open segment tainted so next write MUST fence/roll before writing.
               - Retire this LSN (advance next_lsn) so no unrelated payload can ever reuse it. *)
            c.tainted <- true;
            c.next_lsn <- Int64.add lsn 1L;
            let reason =
              Printf.sprintf "partial write: %d/%d acks (errors: %s)" acked_count c.qa
                (String.concat "; " (List.rev !errs))
            in
            let outcome = Unresolved { request_id = req_id; lsn; reason } in
            Hashtbl.replace c.retry_table req_id { payload_digest = digest; outcome };
            outcome)
          else (
            let sorted = List.sort (fun (_, a) (_, b) -> Int.compare a b) !acks in
            let _, effective_latency_ms = List.nth sorted (c.qa - 1) in
            c.next_lsn <- Int64.add lsn 1L;
            c.lac <- lsn;
            c.active_seg_committed_lsn <- lsn;
            c.seg_last_crc <- frame.chain_crc;
            Hashtbl.replace c.key_heads ck (rev, lsn);
            List.iter
              (fun (n : Node.t) -> Node.advance_lac n ~seg_id:c.active_seg_id ~lac:lsn)
              c.ensemble;
            let receipt =
              {
                lineage = c.lineage;
                stream = c.stream;
                segment_id = c.active_seg_id;
                epoch = c.current_epoch;
                lsn;
                rev;
                lac = c.lac;
                request_id = req_id;
                acked_nodes = List.map fst sorted;
                effective_latency_ms;
              }
            in
            let outcome = Committed receipt in
            Hashtbl.replace c.retry_table req_id { payload_digest = digest; outcome };
            meta_put_best_effort c.meta ~key:("frontier/" ^ c.stream)
              ~value:(Int64.to_string c.lac);
            meta_put_best_effort c.meta ~key:("retries/" ^ req_id)
              ~value:(Printf.sprintf "%s:%Ld:%Ld" digest lsn rev);
            outcome))

(* Demonstrates that a paused zombie writer from an old epoch cannot obtain Qa acks after Fence. *)
let attempt_zombie_append (c : t) ~seg_id ~stale_epoch ~lsn ~entity_type ~key payload :
    (int, string list) result =
  let frame =
    Frame.make ~lineage:c.lineage ~stream:c.stream ~epoch:stale_epoch ~lsn ~prev_key_lsn:None
      ~rev:999L ~commit_ts_ms:9999L ~valid_from_ms:9999L ~entity_type ~key
      ~prev_frame_crc:c.seg_last_crc payload
  in
  let acked = ref 0 in
  let rejections = ref [] in
  List.iter
    (fun (n : Node.t) ->
      match
        Node.rpc_append n ~seg_id ~stream:c.stream ~epoch:stale_epoch ~lac:0L frame
      with
      | Ok _ -> incr acked
      | Error e -> rejections := (Node.id n ^ ":" ^ Node.string_of_error e) :: !rejections)
    c.all_nodes;
  if !acked >= c.qa then Ok !acked else Error (List.rev !rejections)

(* Autonomous repair: target peer pulls authoritative sealed segment matching sealed_catalog
   digest from a healthy peer and verifies digest & chain CRCs before installing. *)
let autonomous_repair (c : t) ~(target : Node.t) ~(seg_id : int64) :
    (Segment.trailer * string, error) result =
  match Hashtbl.find_opt c.sealed_catalog seg_id with
  | None -> Error (No_healthy_source seg_id)
  | Some (auth_tr, holders) -> (
      let rec find_source = function
        | [] -> None
        | n :: rest ->
            if Node.id n = Node.id target || Node.fault n = Node.Crashed then
              find_source rest
            else (
              match Node.rpc_fetch_segment n ~seg_id with
              | Ok seg_copy -> (
                  match Segment.trailer_opt seg_copy with
                  | Some tr when tr.digest_hex = auth_tr.digest_hex -> Some (n, seg_copy)
                  | _ -> find_source rest)
              | Error _ -> find_source rest)
      in
      match find_source c.all_nodes with
      | None -> Error (No_healthy_source seg_id)
      | Some (src, seg_copy) -> (
          match Node.install_repaired_segment target seg_copy with
          | Error e -> Error (Repair_failed e)
          | Ok tr ->
              let tid = Node.id target in
              let holders' = if List.mem tid holders then holders else holders @ [ tid ] in
              Hashtbl.replace c.sealed_catalog seg_id (auth_tr, holders');
              Ok (tr, Node.id src)))

(* Returns ONLY authoritative committed segment views (<= cluster.lac):
   - Sealed segments must match sealed_catalog's authoritative digest.
   - Active open segment is taken at current_epoch and sliced to active_seg_committed_lsn.
   Never picks an uncommitted tail from the longest local replica! *)
let collect_committed_segments (c : t) : Segment.t list =
  let collected = ref [] in
  (* 1. Authoritative sealed segments *)
  let sealed_ids =
    Hashtbl.fold (fun seg_id entry acc -> (seg_id, entry) :: acc) c.sealed_catalog []
    |> List.sort (fun (a, _) (b, _) -> Int64.compare a b)
  in
  List.iter
    (fun (seg_id, ((auth_tr : Segment.trailer), _)) ->
      let found =
        List.find_map
          (fun (n : Node.t) ->
            if Node.fault n = Node.Crashed then None
            else
              match Node.rpc_fetch_segment n ~seg_id with
              | Ok seg_copy -> (
                  match Segment.trailer_opt seg_copy with
                  | Some tr when tr.digest_hex = auth_tr.digest_hex -> Some seg_copy
                  | _ -> None)
              | Error _ -> None)
          c.all_nodes
      in
      match found with
      | Some seg_copy -> collected := seg_copy :: !collected
      | None -> ())
    sealed_ids;
  (* 2. Active open segment, strictly trimmed to active_seg_committed_lsn (<= c.lac) *)
  if c.active_seg_committed_lsn > 0L then (
    let active_candidates =
      List.filter_map
        (fun (n : Node.t) ->
          if Node.fault n = Node.Crashed then None
          else
            match Node.segment_opt n c.active_seg_id with
            | Some seg
              when Segment.epoch seg = c.current_epoch
                   && Segment.last_lsn seg >= c.active_seg_committed_lsn ->
                Some (Segment.snapshot_committed seg ~up_to_lsn:c.active_seg_committed_lsn)
            | _ -> None)
        c.ensemble
    in
    match active_candidates with
    | snap :: _ -> collected := snap :: !collected
    | [] -> ());
  List.rev !collected
  |> List.sort (fun a b -> Int64.compare (Segment.id a) (Segment.id b))

let committed_frames (c : t) : Frame.t list =
  collect_committed_segments c
  |> List.concat_map (fun seg -> Segment.committed_frames seg ~up_to_lsn:c.lac)
  |> List.sort (fun (a : Frame.t) (b : Frame.t) -> Int64.compare a.lsn b.lsn)

let meta_entries (c : t) ~prefix : (string * string * int) list =
  Meta_ring.list c.meta ~prefix

let sealed_catalog (c : t) : (int64 * Segment.trailer * string list) list =
  Hashtbl.fold (fun seg_id (tr, holders) acc -> (seg_id, tr, holders) :: acc) c.sealed_catalog []
  |> List.sort (fun (a, _, _) (b, _, _) -> Int64.compare a b)
