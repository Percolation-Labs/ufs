(* Bounded in-memory snapshot cache with incremental delta advancement and
   automatic durable Checkpoint acceleration for bitemporal HTTP views. *)

type source =
  | Cache_hit
  | Delta_cache
  | Checkpoint
  | Full_fold

type entry_result = {
  snapshot : Reconstruct.snapshot;
  source : source;
  base_lsn : int64 option;
}

type walk_result = {
  walk : Walk_index.t;
  source : source;
  base_lsn : int64 option;
}

type stats = {
  hits : int;
  delta_hits : int;
  checkpoint_hits : int;
  full_folds : int;
  entries : int;
}

type cache_key = {
  lineage : string;
  stream : string;
  known_at : int64;
  valid_at : int64;
  retraction_policy : Reconstruct.retraction_policy;
}

type cached = {
  snapshot : Reconstruct.snapshot;
  mutable walk : Walk_index.t option;
  mutable last_used : int;
}

type t = {
  mu : Mutex.t;
  max_entries : int;
  tbl : (cache_key, cached) Hashtbl.t;
  mutable clock : int;
  mutable hits : int;
  mutable delta_hits : int;
  mutable checkpoint_hits : int;
  mutable full_folds : int;
}

let source_to_string = function
  | Cache_hit -> "cache_hit"
  | Delta_cache -> "delta_cache"
  | Checkpoint -> "checkpoint"
  | Full_fold -> "full_fold"

let create ?(max_entries = 16) () =
  {
    mu = Mutex.create ();
    max_entries = max 1 max_entries;
    tbl = Hashtbl.create (max 8 max_entries);
    clock = 0;
    hits = 0;
    delta_hits = 0;
    checkpoint_hits = 0;
    full_folds = 0;
  }

let with_lock t f =
  Mutex.lock t.mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) f

let touch_locked t entry =
  t.clock <- t.clock + 1;
  entry.last_used <- t.clock

let evict_if_full_locked t =
  while Hashtbl.length t.tbl >= t.max_entries do
    let oldest =
      Hashtbl.fold
        (fun k v acc ->
          match acc with
          | None -> Some (k, v.last_used)
          | Some (_, best_ts) when v.last_used < best_ts -> Some (k, v.last_used)
          | _ -> acc)
        t.tbl None
    in
    match oldest with
    | None -> ()
    | Some (k, _) -> Hashtbl.remove t.tbl k
  done

let put_locked t key snapshot =
  match Hashtbl.find_opt t.tbl key with
  | Some existing ->
      touch_locked t existing;
      existing
  | None ->
      evict_if_full_locked t;
      t.clock <- t.clock + 1;
      let entry = { snapshot; walk = None; last_used = t.clock } in
      Hashtbl.replace t.tbl key entry;
      entry

let best_mem_base_locked t ~lineage ~stream ~known_at ~valid_at ~retraction_policy =
  Hashtbl.fold
    (fun k v acc ->
      if
        k.lineage = lineage && k.stream = stream && k.valid_at = valid_at
        && k.retraction_policy = retraction_policy && k.known_at < known_at
      then
        match acc with
        | None -> Some (k.known_at, v.snapshot)
        | Some (best_lsn, _) when k.known_at > best_lsn -> Some (k.known_at, v.snapshot)
        | _ -> acc
      else acc)
    t.tbl None

let replay_range store ~after_lsn ~known_at =
  let span = Int64.sub known_at after_lsn in
  if span <= 0L then []
  else
    let limit =
      if span > Int64.of_int max_int then max_int else Int64.to_int span
    in
    Disk_store.replay store ~after_lsn ~limit
    |> List.filter (fun (f : Frame.t) -> f.lsn <= known_at)

let checkpoint_of_snapshot ~valid_at ~retraction_policy (s : Reconstruct.snapshot) :
    Checkpoint_codec.checkpoint =
  {
    lineage = s.lineage;
    stream = s.stream;
    cursor_lsn = s.known_at;
    projector_version = s.projector_version;
    valid_at = Some valid_at;
    retraction_policy;
    canonical_hash = s.canonical_hash;
    rows = s.rows;
  }

let try_delta_from_checkpoint store ~retraction_policy ~known_at ~valid_at
    (ckpt : Checkpoint_codec.checkpoint) =
  let delta = replay_range store ~after_lsn:ckpt.cursor_lsn ~known_at in
  if Checkpoint_fold.delta_retracts_pre_checkpoint ~cursor_lsn:ckpt.cursor_lsn delta then
    None
  else
    Some
      (Checkpoint_fold.reconstruct_from_checkpoint ckpt delta ~store ~retraction_policy
         ~known_at ~valid_at)

let codec_ckpt_of (c : Checkpoint.checkpoint) : Checkpoint_codec.checkpoint =
  {
    lineage = c.lineage;
    stream = c.stream;
    cursor_lsn = c.cursor_lsn;
    projector_version = c.projector_version;
    valid_at = c.valid_at;
    retraction_policy = c.retraction_policy;
    canonical_hash = c.canonical_hash;
    rows = c.rows;
  }

let find_disk_checkpoint ~dir ~lineage ~stream ~known_at ~valid_at ~retraction_policy =
  let hit =
    match
      Checkpoint.load_latest ~dir ~lineage ~stream
        ~projector_version:Reconstruct.projector_version ~max_lsn:known_at
        ~valid_at:(Some valid_at) ~retraction_policy
    with
    | Some _ as hit -> hit
    | None when valid_at = Int64.max_int ->
        Checkpoint.load_latest ~dir ~lineage ~stream
          ~projector_version:Reconstruct.projector_version ~max_lsn:known_at
          ~valid_at:None ~retraction_policy
    | None -> None
  in
  Option.map codec_ckpt_of hit

let get_entry t (store : Disk_store.t) ~known_at ~valid_at ~retraction_policy =
  let st = Disk_store.stats store in
  let lineage = st.lineage and stream = st.stream in
  let cacheable = known_at <= st.committed_lsn in
  let key = { lineage; stream; known_at; valid_at; retraction_policy } in
  let exact_or_mem =
    with_lock t (fun () ->
        if cacheable then
          match Hashtbl.find_opt t.tbl key with
          | Some entry ->
              touch_locked t entry;
              t.hits <- t.hits + 1;
              `Hit entry
          | None ->
              `Miss (best_mem_base_locked t ~lineage ~stream ~known_at ~valid_at ~retraction_policy)
        else
          `Miss (best_mem_base_locked t ~lineage ~stream ~known_at ~valid_at ~retraction_policy))
  in
  match exact_or_mem with
  | `Hit entry -> (entry.snapshot, Some entry, Cache_hit, Some known_at)
  | `Miss mem_base ->
      let dir = Filename.dirname st.segment_path in
      let fast_mem_gap = 2048L in
      let mem_delta_attempt () =
        match mem_base with
        | None -> None
        | Some (base_lsn, base_snap) ->
            let ckpt = checkpoint_of_snapshot ~valid_at ~retraction_policy base_snap in
            Option.map (fun s -> (s, Delta_cache, Some base_lsn))
              (try_delta_from_checkpoint store ~retraction_policy ~known_at ~valid_at ckpt)
      in
      let disk_ckpt_attempt () =
        match find_disk_checkpoint ~dir ~lineage ~stream ~known_at ~valid_at ~retraction_policy with
        | None -> None
        | Some ckpt ->
            Option.map (fun s -> (s, Checkpoint, Some ckpt.cursor_lsn))
              (try_delta_from_checkpoint store ~retraction_policy ~known_at ~valid_at ckpt)
      in
      let resolved =
        match mem_base with
        | Some (base_lsn, _) when Int64.sub known_at base_lsn <= fast_mem_gap -> (
            match mem_delta_attempt () with
            | Some _ as hit -> hit
            | None -> disk_ckpt_attempt ())
        | Some (base_lsn, _) -> (
            match find_disk_checkpoint ~dir ~lineage ~stream ~known_at ~valid_at ~retraction_policy with
            | Some ckpt when ckpt.cursor_lsn > base_lsn -> (
                match try_delta_from_checkpoint store ~retraction_policy ~known_at ~valid_at ckpt with
                | Some s -> Some (s, Checkpoint, Some ckpt.cursor_lsn)
                | None -> mem_delta_attempt ())
            | Some ckpt -> (
                match mem_delta_attempt () with
                | Some _ as hit -> hit
                | None ->
                    Option.map (fun s -> (s, Checkpoint, Some ckpt.cursor_lsn))
                      (try_delta_from_checkpoint store ~retraction_policy ~known_at ~valid_at ckpt))
            | None -> mem_delta_attempt ())
        | None -> disk_ckpt_attempt ()
      in
      let snapshot, source, base_lsn =
        match resolved with
        | Some res -> res
        | None ->
            let snap =
              Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~known_at ~valid_at
                ~retraction_policy (Disk_store.frames_at store ~valid_at)
            in
            (snap, Full_fold, None)
      in
      let entry_opt =
        with_lock t (fun () ->
            (match source with
            | Cache_hit -> t.hits <- t.hits + 1
            | Delta_cache -> t.delta_hits <- t.delta_hits + 1
            | Checkpoint -> t.checkpoint_hits <- t.checkpoint_hits + 1
            | Full_fold -> t.full_folds <- t.full_folds + 1);
            if cacheable then Some (put_locked t key snapshot) else None)
      in
      (snapshot, entry_opt, source, base_lsn)

let get t store ~known_at ~valid_at ~retraction_policy : entry_result =
  let snapshot, _, source, base_lsn = get_entry t store ~known_at ~valid_at ~retraction_policy in
  { snapshot; source; base_lsn }

let get_walk t store ~known_at ~valid_at ~retraction_policy : walk_result =
  let snapshot, entry_opt, source, base_lsn = get_entry t store ~known_at ~valid_at ~retraction_policy in
  let walk =
    match entry_opt with
    | None -> Walk_index.create snapshot
    | Some entry -> (
        match with_lock t (fun () -> entry.walk) with
        | Some w -> w
        | None ->
            let w = Walk_index.create snapshot in
            with_lock t (fun () ->
                match entry.walk with
                | Some existing -> existing
                | None -> entry.walk <- Some w; w))
  in
  { walk; source; base_lsn }

let stats t =
  with_lock t (fun () ->
      {
        hits = t.hits;
        delta_hits = t.delta_hits;
        checkpoint_hits = t.checkpoint_hits;
        full_folds = t.full_folds;
        entries = Hashtbl.length t.tbl;
      })

let clear t =
  with_lock t (fun () -> Hashtbl.clear t.tbl)
