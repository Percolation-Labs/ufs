(* Embedded 3-peer metadata CAS ring + parallel E=3/Qw=3/Qa=2 quorum simulator + autonomous repair. *)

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
    List.fold_left (fun acc (n : Node.t) -> if n.fault = Node.Crashed then acc else acc + 1) 0 m.voters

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
  segment_id : int64;
  epoch : int64;
  lsn : int64;
  rev : int64;
  lac : int64;
  acked_nodes : string list;
  effective_latency_ms : int;
}

type t = {
  stream : string;
  qa : int;
  all_nodes : Node.t list;
  meta : Meta_ring.t;
  mutable ensemble : Node.t list;
  mutable active_seg_id : int64;
  mutable current_epoch : int64;
  mutable next_lsn : int64;
  mutable lac : int64;
  mutable seg_last_crc : int32;
  key_heads : (string, int64 * int64) Hashtbl.t;
  (* composite_key -> (latest_rev, latest_lsn) *)
  sealed_catalog : (int64, Segment.trailer * string list) Hashtbl.t;
}

let string_of_node_error = function
  | Node.Node_down id -> "node_down:" ^ id
  | Node.Segment_not_found id -> Printf.sprintf "seg_not_found:%Ld" id
  | Node.Segment_error (Segment.Fenced { segment_id; segment_epoch }) ->
      Printf.sprintf "fenced(seg=%Ld,epoch=%Ld)" segment_id segment_epoch
  | Node.Segment_error (Segment.Already_sealed id) -> Printf.sprintf "already_sealed:%Ld" id
  | Node.Segment_error (Segment.Stale_epoch { expected; got }) ->
      Printf.sprintf "stale_epoch(expected=%Ld,got=%Ld)" expected got
  | Node.Segment_error (Segment.Non_monotonic_lsn { last_lsn; got }) ->
      Printf.sprintf "non_monotonic_lsn(last=%Ld,got=%Ld)" last_lsn got
  | Node.Segment_error (Segment.Corrupt_crc lsn) -> Printf.sprintf "corrupt_crc:%Ld" lsn
  | Node.Segment_error (Segment.Digest_mismatch _) -> "digest_mismatch"
  | Node.Segment_error (Segment.Not_sealed id) -> Printf.sprintf "not_sealed:%Ld" id

let ensemble_ids nodes = List.map (fun (n : Node.t) -> n.id) nodes

let bootstrap ~stream ~voters ~standby : t =
  let meta = Meta_ring.create voters in
  let ensemble_str = String.concat "," (ensemble_ids voters) in
  ignore (Meta_ring.cas meta ~key:("streams/" ^ stream) ~expect:None ~value:("epoch=1;seg=1;ens=" ^ ensemble_str));
  {
    stream;
    qa = 2;
    all_nodes = voters @ standby;
    meta;
    ensemble = voters;
    active_seg_id = 1L;
    current_epoch = 1L;
    next_lsn = 1L;
    lac = 0L;
    seg_last_crc = 0l;
    key_heads = Hashtbl.create 64;
    sealed_catalog = Hashtbl.create 16;
  }

let quorum_append (c : t) ~commit_ts_ms ~valid_from_ms ?valid_to_ms ~entity_type ~key
    ?(kind = Frame.Live) ?(refs = []) payload : (commit_receipt, error) result =
  let ck = Frame.composite_key ~entity_type ~key in
  let prev_key_lsn, rev =
    match Hashtbl.find_opt c.key_heads ck with
    | None -> (None, 1L)
    | Some (prev_rev, prev_lsn) -> (Some prev_lsn, Int64.add prev_rev 1L)
  in
  let lsn = c.next_lsn in
  let frame =
    Frame.make ~epoch:c.current_epoch ~lsn ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms
      ?valid_to_ms ~entity_type ~key ~kind ~refs ~prev_frame_crc:c.seg_last_crc payload
  in
  let acks = ref [] in
  let errs = ref [] in
  List.iter
    (fun (n : Node.t) ->
      match Node.rpc_append n ~seg_id:c.active_seg_id ~stream:c.stream ~epoch:c.current_epoch ~lac:c.lac frame with
      | Ok (_, lat_ms) -> acks := (n.id, lat_ms) :: !acks
      | Error e -> errs := string_of_node_error e :: !errs)
    c.ensemble;
  if List.length !acks < c.qa then
    Error (Quorum_not_reached { required = c.qa; acked = List.length !acks; errors = List.rev !errs })
  else (
    let sorted = List.sort (fun (_, a) (_, b) -> Int.compare a b) !acks in
    (* BookKeeper Qa=2 tail-latency immunity: caller waits only for the Qa-th fastest disk. *)
    let _, effective_latency_ms = List.nth sorted (c.qa - 1) in
    c.next_lsn <- Int64.add lsn 1L;
    c.lac <- lsn;
    c.seg_last_crc <- frame.chain_crc;
    Hashtbl.replace c.key_heads ck (rev, lsn);
    List.iter (fun (n : Node.t) -> Node.update_lac n c.lac) c.ensemble;
    Ok
      {
        segment_id = c.active_seg_id;
        epoch = c.current_epoch;
        lsn;
        rev;
        lac = c.lac;
        acked_nodes = List.map fst sorted;
        effective_latency_ms;
      })

(* Demonstrates that a paused zombie writer from an old epoch cannot obtain Qa acks after Fence. *)
let attempt_zombie_append (c : t) ~seg_id ~stale_epoch ~lsn ~entity_type ~key payload :
    (int, string list) result =
  let frame =
    Frame.make ~epoch:stale_epoch ~lsn ~prev_key_lsn:None ~rev:999L ~commit_ts_ms:9999L
      ~valid_from_ms:9999L ~entity_type ~key ~prev_frame_crc:c.seg_last_crc payload
  in
  let acked = ref 0 in
  let rejections = ref [] in
  List.iter
    (fun (n : Node.t) ->
      match Node.rpc_append n ~seg_id ~stream:c.stream ~epoch:stale_epoch ~lac:c.lac frame with
      | Ok _ -> incr acked
      | Error e -> rejections := (n.id ^ ":" ^ string_of_node_error e) :: !rejections)
    c.all_nodes;
  if !acked >= c.qa then Ok !acked else Error (List.rev !rejections)

let pick_hungriest_ensemble (c : t) ~size : Node.t list =
  c.all_nodes
  |> List.map (fun n -> (n, (Node.appetite n).score))
  |> List.filter (fun (_, score) -> score > 0.0)
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
  |> List.filteri (fun i _ -> i < size)
  |> List.map fst

(* Quorum Fence + Seal old segment + CAS ensemble swap to hungriest peers + open next segment. *)
let fence_seal_and_roll (c : t) : (Segment.trailer * int64 * string list, error) result =
  let old_seg = c.active_seg_id in
  let old_epoch = c.current_epoch in
  let fenced = ref 0 in
  let errs = ref [] in
  List.iter
    (fun (n : Node.t) ->
      match Node.rpc_fence n ~seg_id:old_seg ~epoch:old_epoch with
      | Ok _ -> incr fenced
      | Error e -> errs := string_of_node_error e :: !errs)
    c.ensemble;
  if !fenced < c.qa then
    Error (Quorum_not_reached { required = c.qa; acked = !fenced; errors = List.rev !errs })
  else
    let sealed_trailer = ref None in
    let holders = ref [] in
    List.iter
      (fun (n : Node.t) ->
        match Node.rpc_seal n ~seg_id:old_seg ~epoch:old_epoch with
        | Ok tr ->
            sealed_trailer := Some tr;
            holders := n.id :: !holders
        | Error _ -> ())
      c.ensemble;
    match !sealed_trailer with
    | None -> Error (No_healthy_source old_seg)
    | Some tr -> (
        Hashtbl.replace c.sealed_catalog old_seg (tr, List.rev !holders);
        let new_epoch = Int64.add old_epoch 1L in
        let new_seg = Int64.add old_seg 1L in
        let new_ens = pick_hungriest_ensemble c ~size:3 in
        let key = "streams/" ^ c.stream in
        let expect = match Meta_ring.get c.meta ~key with None -> None | Some (_, v) -> Some v in
        let value =
          Printf.sprintf "epoch=%Ld;seg=%Ld;ens=%s" new_epoch new_seg
            (String.concat "," (ensemble_ids new_ens))
        in
        match Meta_ring.cas c.meta ~key ~expect ~value with
        | Error me -> Error (Metadata_error me)
        | Ok _ ->
            c.current_epoch <- new_epoch;
            c.active_seg_id <- new_seg;
            c.ensemble <- new_ens;
            c.seg_last_crc <- 0l;
            Ok (tr, new_seg, ensemble_ids new_ens))

(* Autonomous Rendezvous repair: target peer pulls sealed immutable segment from a healthy peer and verifies digest. *)
let autonomous_repair (c : t) ~(target : Node.t) ~(seg_id : int64) : (Segment.trailer * string, error) result =
  let source_opt =
    List.find_opt
      (fun (n : Node.t) -> n.id <> target.id && n.fault <> Node.Crashed && Node.has_segment n seg_id)
      c.all_nodes
  in
  match source_opt with
  | None -> Error (No_healthy_source seg_id)
  | Some src -> (
      match Node.rpc_fetch_segment src ~seg_id with
      | Error e -> Error (Repair_failed e)
      | Ok seg_copy -> (
          match Node.install_repaired_segment target seg_copy with
          | Error e -> Error (Repair_failed e)
          | Ok tr ->
              (match Hashtbl.find_opt c.sealed_catalog seg_id with
              | Some (old_tr, holders) ->
                  let holders' = if List.mem target.id holders then holders else holders @ [ target.id ] in
                  Hashtbl.replace c.sealed_catalog seg_id (old_tr, holders')
              | None -> ());
              Ok (tr, src.id)))

let collect_committed_segments (c : t) : Segment.t list =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun (n : Node.t) ->
      if n.fault <> Node.Crashed then
        List.iter
          (fun (seg : Segment.t) ->
            match Hashtbl.find_opt seen seg.id with
            | Some (prev : Segment.t) when prev.last_lsn >= seg.last_lsn -> ()
            | _ -> Hashtbl.replace seen seg.id seg)
          (Node.all_segments n))
    c.all_nodes;
  Hashtbl.fold (fun _ seg acc -> seg :: acc) seen []
  |> List.sort (fun (a : Segment.t) (b : Segment.t) -> Int64.compare a.id b.id)
