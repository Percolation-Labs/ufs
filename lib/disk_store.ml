open Disk_io
open Disk_meta
(* Durable single-node on-disk record store (UFS-DURABLE-1 / UFS-COMMIT-1). *)

let header_len = 8
let max_record_bytes = 16 * 1024 * 1024
let default_stream = "default"
let segment_filename = "seg-00000001.rcl"
let meta_filename = "meta.rcl"

type receipt = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  rev : int64;
  commit_ts_ms : int64;
  deduplicated : bool;
}

type append_input = {
  request_id : string;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : Frame.kind;
  schema : string;
  author : string;
  basis : Frame.cursor list;
  refs : Frame.ref_edge list;
  payload : string;
  expected_rev : int64 option;
  expected_lsn : int64 option;
}

type append_outcome =
  | Committed of receipt
  | Rejected of string
  | Unresolved of { request_id : string; reason : string }

type recovery_report = {
  recovered_records : int;
  recovered_lsn : int64;
  truncated_bytes : int;
  valid_end_offset : int;
}

type stats = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  record_count : int;
  disk_bytes : int;
  truncated_bytes_on_open : int;
  segment_path : string;
}

type key_summary = {
  entity_type : string;
  key : string;
  latest_rev : int64;
  latest_lsn : int64;
}

type t = {
  lineage : string;
  stream : string;
  epoch : int64;
  max_bytes : int option;
  segments : Disk_segments.t;
  owner_pid : int;
  lock : Store_lock.t;
  mutable fenced : bool;
  mutable closed : bool;
  mutable committed_lsn : int64;
  mutable last_chain_crc : int32;
  mutable disk_bytes : int;
  tiered : bool;
  has_bounded_validity : bool ref;
  recovery : recovery_report;
  frames : Frame.t Dynarray.t;
  keydir : (string, Frame.t) Hashtbl.t;
  retracts_by_target : (int64, Frame.t list) Hashtbl.t;
  retry_table : (string, string * receipt) Hashtbl.t;
  retry_order : string Queue.t;
  max_retry_entries : int option;
}

(* --- Low-level EINTR-safe POSIX I/O helpers --- *)

(* --- Buffered sequential file reader --- *)

let hex_of_bytes (b : bytes) : string =
  let len = Bytes.length b in
  let out = Bytes.create (len * 2) in
  let hex = "0123456789abcdef" in
  for i = 0 to len - 1 do
    let v = Char.code (Bytes.get b i) in
    Bytes.set out (i * 2) hex.[v lsr 4];
    Bytes.set out ((i * 2) + 1) hex.[v land 0x0f]
  done;
  Bytes.unsafe_to_string out

let generate_lineage () : string =
  let buf = Bytes.create 16 in
  let filled =
    try
      let fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () -> read_exact_fd fd buf 0 16)
    with Unix.Unix_error _ -> false
  in
  if filled then hex_of_bytes buf
  else
    let st = Random.State.make_self_init () in
    let seed =
      Printf.sprintf "%f:%d:%Ld:%Ld" (Unix.gettimeofday ()) (Unix.getpid ())
        (Random.State.int64 st Int64.max_int)
        (Random.State.int64 st Int64.max_int)
    in
    String.sub (Digest.BLAKE256.to_hex (Digest.BLAKE256.string seed)) 0 32

(* --- Atomic meta.rcl codec and persistence --- *)

(* --- Frame indexing helper --- *)

let payload_digest_of_frame (f : Frame.t) : string =
  Frame.payload_digest ~valid_from_ms:f.Frame.valid_from_ms
    ~valid_to_ms:f.Frame.valid_to_ms ~entity_type:f.Frame.entity_type
    ~key:f.Frame.key ~kind:f.Frame.kind ~schema:f.Frame.schema ~author:f.Frame.author
    ~basis:f.Frame.basis ~refs:f.Frame.refs ~payload:f.Frame.payload

let receipt_of_frame (f : Frame.t) : receipt =
  {
    lineage = f.Frame.lineage;
    stream = f.Frame.stream;
    epoch = f.Frame.epoch;
    lsn = f.Frame.lsn;
    rev = f.Frame.rev;
    commit_ts_ms = f.Frame.commit_ts_ms;
    deduplicated = false;
  }

let index_committed_frame ?(record_retry = true) ~tiered ~has_bounded_validity ~stream ~frames ~keydir ~retracts_by_target
    ~retry_table ~retry_order ~max_retry_entries (f : Frame.t) (pdigest : string) (rcpt : receipt) : unit =
  if not tiered then Dynarray.add_last frames f;
  if Option.is_some f.Frame.valid_to_ms then has_bounded_validity := true;
  let ckey =
    Frame.composite_key ~stream ~entity_type:f.Frame.entity_type
      ~key:f.Frame.key
  in
  Hashtbl.replace keydir ckey f;
  (match f.Frame.kind with
  | Frame.Retract target_lsn ->
      let existing =
        match Hashtbl.find_opt retracts_by_target target_lsn with
        | Some xs -> xs
        | None -> []
      in
      Hashtbl.replace retracts_by_target target_lsn (f :: existing)
  | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ());
  if record_retry && f.Frame.request_id <> "" then (
    if not (Hashtbl.mem retry_table f.Frame.request_id) then
      Queue.push f.Frame.request_id retry_order;
    Hashtbl.replace retry_table f.Frame.request_id (pdigest, rcpt);
    match max_retry_entries with
    | Some cap when cap > 0 ->
        while Hashtbl.length retry_table > cap && not (Queue.is_empty retry_order) do
          Hashtbl.remove retry_table (Queue.pop retry_order)
        done
    | _ -> ())

(* --- Store open & crash / torn-tail recovery --- *)

let file_exists = Sys.file_exists

let metadata_for_open dir ?max_bytes ?stream ?lineage () =
  let meta_path = Filename.concat dir meta_filename in
  let segment_path = Filename.concat dir segment_filename in
  let existing = file_exists meta_path in
  if (not existing) && file_exists segment_path && (Unix.stat segment_path).Unix.st_size > 0
  then failwith "missing metadata for existing segment";
  let m =
    if existing then
      match read_meta meta_path with Ok m -> m | Error e -> failwith e
    else
      {
        lineage = (match lineage with Some l when l <> "" -> l | _ -> generate_lineage ());
        stream = Option.value ~default:default_stream stream;
        epoch = 1L;
        committed_lsn = 0L;
        committed_bytes = Some header_len;
        max_bytes;
        segments = [];
        applied_raft_index = 0L;
        applied_raft_term = 0L;
      }
  in
  (match stream with Some s when s <> m.stream -> failwith "stream mismatch" | _ -> ());
  (match lineage with Some l when l <> "" && l <> m.lineage -> failwith "lineage mismatch" | _ -> ());
  if existing && not (file_exists segment_path) then failwith "missing committed segment";
  ({ m with max_bytes = (match max_bytes with None -> m.max_bytes | some -> some) }, existing)

let recovered_report (r : Disk_segments.open_summary) =
  { recovered_records = r.recovered_records; recovered_lsn = r.last_lsn; truncated_bytes = r.truncated_bytes; valid_end_offset = r.end_offset }

let recovered_handle lock segments ~tiered ~has_bounded_validity ~max_retry_entries (m : Disk_meta.t)
    (r : Disk_segments.open_summary) ~frames ~keydir ~retry_table ~retry_order ~retracts_by_target =
  { lineage = m.lineage; stream = m.stream; epoch = m.epoch; max_bytes = m.max_bytes; segments;
    owner_pid = Unix.getpid (); lock; fenced = false; closed = false;
    committed_lsn = r.last_lsn; last_chain_crc = r.last_crc; disk_bytes = r.end_offset;
    tiered; has_bounded_validity; recovery = recovered_report r;
    frames; keydir; retry_table; retry_order; max_retry_entries; retracts_by_target }

let initialize dir ?max_bytes ?stream ?lineage ~max_segment_bytes ~max_retry_entries ~max_hot_segments lock =
  let m, existing = metadata_for_open dir ?max_bytes ?stream ?lineage () in
  let tiered = Option.is_some max_hot_segments and has_bounded_validity = ref false in
  let frames = Dynarray.create () and keydir = Hashtbl.create (if tiered then 65_536 else 256) in
  let retry_table = Hashtbl.create 256 and retry_order = Queue.create () in
  let retracts_by_target = Hashtbl.create 256 in
  let on_frame f =
    let need_retry =
      match max_retry_entries with
      | Some cap when cap > 0 && Int64.sub m.committed_lsn f.Frame.lsn >= Int64.of_int cap -> false
      | _ -> true
    in
    let pdigest = if need_retry then payload_digest_of_frame f else "" in
    index_committed_frame ~record_retry:need_retry ~tiered ~has_bounded_validity ~stream:m.stream ~frames ~keydir ~retracts_by_target
      ~retry_table ~retry_order ~max_retry_entries
      f pdigest (receipt_of_frame f)
  in
  let on_keydir_snap snap =
    Disk_keydir_snap.apply_to_tables ~stream:m.stream ~keydir ~retracts_by_target ~retry_order
      ~on_retry:(fun r ->
        let rcpt = { lineage = m.lineage; stream = m.stream; epoch = r.epoch; lsn = r.lsn; rev = r.rev; commit_ts_ms = r.commit_ts_ms; deduplicated = false } in
        Hashtbl.replace retry_table r.req_id (r.pdigest, rcpt)) snap
  in
  let on_bounded_validity () = has_bounded_validity := true in
  let segments, r =
    Disk_segments.open_files ~dir ~max_segment_bytes ?max_hot_segments ?max_retry_entries
      ~on_frame ~on_bounded_validity ~on_keydir_snap ~existing m
  in
  let m = { m with committed_lsn = r.last_lsn; committed_bytes = Some r.end_offset } in
  recovered_handle lock segments ~tiered ~has_bounded_validity ~max_retry_entries m r ~frames ~keydir ~retry_table ~retry_order ~retracts_by_target

let open_store ~dir ?max_bytes ?stream ?lineage ?(max_segment_bytes = 64 * 1024 * 1024)
    ?max_retry_entries ?max_hot_segments () =
  if max_segment_bytes < 8 then Error "max_segment_bytes must be at least 8"
  else
    match max_bytes with
    | Some n when n < 0 -> Error "negative max_bytes"
    | _ -> (
        match mkdir_p dir with
        | Error e -> Error e
        | Ok () -> (
            match Store_lock.acquire ~dir with
            | Error e -> Error e
            | Ok lock -> (
                try Ok (initialize dir ?max_bytes ?stream ?lineage ~max_segment_bytes ~max_retry_entries ~max_hot_segments lock)
                with
                | (Failure _ | Unix.Unix_error _) as e ->
                    Store_lock.release lock;
                    Error (Printexc.to_string e)
                | e ->
                    Store_lock.release lock;
                    raise e)))

(* --- Durable single & batched appends --- *)

type planned_slot =
  | Existing_dedup of receipt
  | Fixed_reject of string
  | Staged_new of { request_id : string; receipt : receipt }
  | Staged_dedup of { request_id : string; receipt : receipt }

type staged_entry = {
  frame : Frame.t;
  rec_bytes : string;
  pdigest : string;
  receipt : receipt;
}

let append_batch_internal ?(atomic = false) ?raft_cursor (t : t) (inputs : append_input list) : append_outcome list =
  let advance_only () =
    match raft_cursor with
    | Some (index, term) -> (
        try
          Disk_segments.advance_raft_cursor t.segments ~index ~term;
          Ok ()
        with e ->
          t.fenced <- true;
          Error (Printexc.to_string e))
    | None -> Ok ()
  in
  match inputs with
  | [] ->
      ignore (advance_only ());
      []
  | _ -> (
      if t.fenced || t.owner_pid <> Unix.getpid () then
        List.map (fun (i : append_input) -> Unresolved { request_id = i.request_id; reason = "store fenced; reopen required" }) inputs
      else if t.closed then List.map (fun _ -> Rejected "store_closed") inputs
      else
        let entry_epoch = match raft_cursor with Some (_, tm) when tm > 0L -> tm | _ -> t.epoch in
        let stage_lsn = ref t.committed_lsn and stage_crc = ref t.last_chain_crc in
        let stage_keydir : (string, Frame.t) Hashtbl.t = Hashtbl.create 16 in
        let stage_retry : (string, string * receipt) Hashtbl.t = Hashtbl.create 16 in
        let staged_rev : staged_entry list ref = ref [] and total_new_bytes = ref 0 in
        let plan_one (inp : append_input) : planned_slot =
          if raft_cursor <> None && String.trim inp.request_id = "" then
            Fixed_reject "request_id is required in replicated mode"
          else
          match Frame.provenance_error ~schema:inp.schema ~author:inp.author ~basis:inp.basis with
          | Some reason -> Fixed_reject reason
          | None ->
          let pdigest =
            if inp.request_id = "" then ""
            else
              Frame.payload_digest ~valid_from_ms:inp.valid_from_ms ~valid_to_ms:inp.valid_to_ms
                ~entity_type:inp.entity_type ~key:inp.key ~kind:inp.kind ~schema:inp.schema
                ~author:inp.author ~basis:inp.basis ~refs:inp.refs ~payload:inp.payload
          in
          let check_existing = if inp.request_id = "" then None else Hashtbl.find_opt t.retry_table inp.request_id in
          match check_existing with
          | Some (orig_digest, orig_rcpt) ->
              if String.equal orig_digest pdigest then Existing_dedup { orig_rcpt with deduplicated = true }
              else Fixed_reject "request_id payload conflict"
          | None -> (
              let check_staged = if inp.request_id = "" then None else Hashtbl.find_opt stage_retry inp.request_id in
              match check_staged with
              | Some (orig_digest, orig_rcpt) ->
                  if String.equal orig_digest pdigest then
                    Staged_dedup { request_id = inp.request_id; receipt = { orig_rcpt with deduplicated = true } }
                  else Fixed_reject "request_id payload conflict"
              | None ->
                  let ckey = Frame.composite_key ~stream:t.stream ~entity_type:inp.entity_type ~key:inp.key in
                  let prev_frame =
                    match Hashtbl.find_opt stage_keydir ckey with
                    | Some _ as found -> found
                    | None -> Hashtbl.find_opt t.keydir ckey
                  in
                  let cur_rev = match prev_frame with None -> 0L | Some pf -> pf.Frame.rev in
                  let cas_err =
                    match inp.expected_rev with
                    | Some exp when exp <> cur_rev ->
                        Some (Printf.sprintf "expected_rev mismatch: expected %Ld, actual %Ld" exp cur_rev)
                    | _ -> (
                        match inp.expected_lsn with
                        | Some exp when exp <> !stage_lsn ->
                            Some (Printf.sprintf "expected_lsn mismatch: expected %Ld, actual %Ld" exp !stage_lsn)
                        | _ -> None)
                  in
                  match cas_err with
                  | Some msg -> Fixed_reject msg
                  | None ->
                  let prev_key_lsn, rev =
                    match prev_frame with
                    | None -> (None, 1L)
                    | Some pf -> (Some pf.Frame.lsn, Int64.succ pf.Frame.rev)
                  in
                  let next_lsn = Int64.succ !stage_lsn in
                  let frame, rec_bytes =
                    Frame.make_and_encode ~lineage:t.lineage ~stream:t.stream ~epoch:entry_epoch ~lsn:next_lsn
                      ~request_id:inp.request_id ~prev_key_lsn ~rev ~commit_ts_ms:inp.commit_ts_ms
                      ~valid_from_ms:inp.valid_from_ms ?valid_to_ms:inp.valid_to_ms
                      ~entity_type:inp.entity_type ~key:inp.key ~kind:inp.kind ~schema:inp.schema
                      ~author:inp.author ~basis:inp.basis ~refs:inp.refs ~prev_frame_crc:!stage_crc inp.payload
                  in
                  let rec_len = String.length rec_bytes in
                  if rec_len = 0 || rec_len > max_record_bytes || rec_len + 16 > Disk_segments.max_segment_bytes t.segments
                  then Fixed_reject "record_too_large"
                  else (
                    stage_lsn := next_lsn;
                    stage_crc := frame.Frame.chain_crc;
                    Hashtbl.replace stage_keydir ckey frame;
                    let rcpt = { lineage = t.lineage; stream = t.stream; epoch = entry_epoch; lsn = next_lsn; rev; commit_ts_ms = inp.commit_ts_ms; deduplicated = false } in
                    if inp.request_id <> "" then Hashtbl.replace stage_retry inp.request_id (pdigest, rcpt);
                    staged_rev := { frame; rec_bytes; pdigest; receipt = rcpt } :: !staged_rev;
                    total_new_bytes := !total_new_bytes + 8 + rec_len;
                    Staged_new { request_id = inp.request_id; receipt = rcpt }))
        in
        let planned = List.map plan_one inputs in
        let first_reject = List.find_map (function Fixed_reject msg -> Some msg | _ -> None) planned in
        match (atomic, first_reject) with
        | true, Some msg ->
            ignore (advance_only ());
            List.map (fun _ -> Rejected msg) planned
        | _ -> (
        let staged = List.rev !staged_rev in
        match staged with
        | [] ->
            ignore (advance_only ());
            List.map (function Existing_dedup r -> Committed r | Fixed_reject msg -> Rejected msg | Staged_new { receipt; _ } | Staged_dedup { receipt; _ } -> Committed receipt) planned
        | _ -> (
            let needed = !total_new_bytes in
            let exceeds_capacity =
              match t.max_bytes with
              | None -> false
              | Some limit ->
                  t.disk_bytes + needed + Disk_segments.header_bytes t.segments (List.map (fun e -> String.length e.rec_bytes + 8) staged) > limit
            in
            if exceeds_capacity then (
              ignore (advance_only ());
              if atomic then List.map (fun _ -> Rejected "storage_full") planned
              else List.map (function Existing_dedup r -> Committed r | Fixed_reject msg -> Rejected msg | Staged_new _ | Staged_dedup _ -> Rejected "storage_full") planned)
            else
              let buf = Bytes.create needed in
              let pos = ref 0 in
              List.iter
                (fun entry ->
                  let rec_len = String.length entry.rec_bytes in
                  let start = !pos in
                  Bytes.set_int32_be buf start (Int32.of_int rec_len);
                  Bytes.blit_string entry.rec_bytes 0 buf (start + 4) rec_len;
                  Bytes.set_int32_be buf (start + 4 + rec_len) (Crc.crc32c_sub (Bytes.unsafe_to_string buf) start (4 + rec_len));
                  pos := start + 8 + rec_len)
                staged;
              let io_res =
                try
                  Disk_segments.append ?raft_cursor t.segments buf (List.map (fun e -> e.frame) staged);
                  Ok ()
                with e ->
                  t.fenced <- true;
                  Error (Printexc.to_string e)
              in
              match io_res with
              | Error reason ->
                  List.map (function Existing_dedup r -> Committed r | Fixed_reject msg -> Rejected msg | Staged_new { request_id; _ } | Staged_dedup { request_id; _ } -> Unresolved { request_id; reason }) planned
              | Ok () ->
                  List.iter
                    (fun entry ->
                      t.committed_lsn <- entry.frame.Frame.lsn;
                      t.last_chain_crc <- entry.frame.Frame.chain_crc;
                      index_committed_frame ~tiered:t.tiered ~has_bounded_validity:t.has_bounded_validity ~stream:t.stream ~frames:t.frames ~keydir:t.keydir ~retracts_by_target:t.retracts_by_target ~retry_table:t.retry_table ~retry_order:t.retry_order ~max_retry_entries:t.max_retry_entries entry.frame entry.pdigest entry.receipt)
                    staged;
                  t.disk_bytes <- Disk_segments.bytes t.segments;
                  List.map (function Existing_dedup r | Staged_new { receipt = r; _ } | Staged_dedup { receipt = r; _ } -> Committed r | Fixed_reject msg -> Rejected msg) planned)))

let append_batch t ?atomic inputs = append_batch_internal ?atomic t inputs
let apply_raft_batch t ?atomic ~raft_index ~raft_term inputs = append_batch_internal ?atomic ~raft_cursor:(raft_index, raft_term) t inputs
let applied_raft_cursor t = Disk_segments.raft_cursor t.segments
let segment_extents t = Disk_segments.extents t.segments

let append (t : t) (inp : append_input) : append_outcome =
  match append_batch t [ inp ] with
  | [ outcome ] -> outcome
  | _ -> Rejected "internal_error"

(* --- Read & Integrity APIs --- *)

let find_by_lsn (t : t) (target : int64) : Frame.t option =
  if t.tiered then Disk_segments.find_lsn t.segments target
  else
    let n = Dynarray.length t.frames in
    if n = 0 || target <= 0L then None
    else
      let guess = Int64.to_int (Int64.sub target 1L) in
      if guess >= 0 && guess < n && Int64.equal (Dynarray.get t.frames guess).Frame.lsn target then
        Some (Dynarray.get t.frames guess)
      else
        let rec bsearch lo hi =
          if lo >= hi then None
          else
            let mid = lo + ((hi - lo) / 2) in
            let f = Dynarray.get t.frames mid in
            let c = Int64.compare f.Frame.lsn target in
            if c = 0 then Some f else if c < 0 then bsearch (mid + 1) hi else bsearch lo mid
        in
        bsearch 0 n

let get_key (t : t) ~entity_type ~key : Frame.t option =
  let ckey = Frame.composite_key ~stream:t.stream ~entity_type ~key in
  Hashtbl.find_opt t.keydir ckey

let history_walk (t : t) ~entity_type ~key ~limit : Frame.t list =
  if limit <= 0 then []
  else
    match get_key t ~entity_type ~key with
    | None -> []
    | Some head ->
        let rec walk acc rem (f : Frame.t) =
          let acc = f :: acc in
          let rem = rem - 1 in
          if rem <= 0 then List.rev acc
          else
            match f.Frame.prev_key_lsn with
            | None -> List.rev acc
            | Some prev_lsn -> (
                match find_by_lsn t prev_lsn with
                | None -> List.rev acc
                | Some prev_f -> walk acc rem prev_f)
        in
        walk [] limit head

let key_frames (t : t) ~entity_type ~key : Frame.t list =
  let ckey = Frame.composite_key ~stream:t.stream ~entity_type ~key in
  match Hashtbl.find_opt t.keydir ckey with
  | None -> []
  | Some head ->
      let seen = Hashtbl.create 16 in
      let queue = Queue.create () in
      let enqueue (f : Frame.t) =
        if not (Hashtbl.mem seen f.Frame.lsn) then (
          Hashtbl.replace seen f.Frame.lsn f;
          Queue.add f queue)
      in
      let rec walk_prev (f : Frame.t) =
        enqueue f;
        match f.Frame.prev_key_lsn with
        | None -> ()
        | Some prev_lsn -> (
            match find_by_lsn t prev_lsn with
            | None -> ()
            | Some prev_f -> walk_prev prev_f)
      in
      walk_prev head;
      while not (Queue.is_empty queue) do
        let cur = Queue.take queue in
        match Hashtbl.find_opt t.retracts_by_target cur.Frame.lsn with
        | None -> ()
        | Some retrs -> List.iter enqueue retrs
      done;
      Hashtbl.fold (fun _ f acc -> f :: acc) seen []
      |> List.sort (fun (a : Frame.t) (b : Frame.t) ->
          Int64.compare a.lsn b.lsn)

let list_keys ?entity_type ?prefix ?(limit = 100) (t : t) : key_summary list =
  if limit <= 0 then []
  else
    let matched =
      Hashtbl.fold
        (fun _ (f : Frame.t) acc ->
          let type_ok =
            match entity_type with
            | None -> true
            | Some et -> String.equal f.Frame.entity_type et
          in
          let prefix_ok =
            match prefix with
            | None | Some "" -> true
            | Some p -> String.starts_with ~prefix:p f.Frame.key
          in
          if type_ok && prefix_ok then
            {
              entity_type = f.Frame.entity_type;
              key = f.Frame.key;
              latest_rev = f.Frame.rev;
              latest_lsn = f.Frame.lsn;
            }
            :: acc
          else acc)
        t.keydir []
      |> List.sort (fun a b ->
          match String.compare a.entity_type b.entity_type with
          | 0 -> String.compare a.key b.key
          | c -> c)
    in
    let rec take n acc = function
      | [] -> List.rev acc
      | _ when n <= 0 -> List.rev acc
      | x :: xs -> take (n - 1) (x :: acc) xs
    in
    take limit [] matched

let committed_frames (t : t) : Frame.t list =
  if t.tiered then Disk_segments.all_frames t.segments else Dynarray.to_list t.frames

let replay (t : t) ~after_lsn ~limit : Frame.t list =
  if t.tiered then Disk_segments.replay t.segments ~after_lsn ~limit
  else
    let n = Dynarray.length t.frames in
    if limit <= 0 || n = 0 then []
    else
      (* Binary search for the first frame with lsn > after_lsn. *)
      let rec bsearch lo hi =
        if lo >= hi then lo
        else
          let mid = lo + ((hi - lo) / 2) in
          let f = Dynarray.get t.frames mid in
          if Int64.compare f.Frame.lsn after_lsn <= 0 then bsearch (mid + 1) hi
          else bsearch lo mid
      in
      let start = bsearch 0 n in
      let stop = start + Int.min (n - start) limit in
      let rec collect idx acc =
        if idx < start then acc
        else collect (idx - 1) (Dynarray.get t.frames idx :: acc)
      in
      collect (stop - 1) []

let verify_disk t =
  if t.fenced || t.owner_pid <> Unix.getpid () then
    Error "store fenced; reopen required"
  else Disk_segments.verify t.segments

let sealed_segments t = Disk_segments.sealed t.segments

let segment_frames t ~segment =
  if t.fenced || t.closed || t.owner_pid <> Unix.getpid () then
    Error "store unavailable"
  else Disk_segments.frames t.segments ~segment

let frames_at t ~valid_at = Disk_segments.candidates t.segments ~valid_at

let head_frames_if_fast t =
  if Hashtbl.length t.retracts_by_target = 0 && not !(t.has_bounded_validity) then
    Some (Hashtbl.fold (fun _ f acc -> f :: acc) t.keydir [])
  else None
let recovery_report (t : t) : recovery_report = t.recovery

let stats (t : t) : stats =
  {
    lineage = t.lineage;
    stream = t.stream;
    epoch = t.epoch;
    committed_lsn = t.committed_lsn;
    record_count = if t.tiered then Disk_segments.total_records t.segments else Dynarray.length t.frames;
    disk_bytes = t.disk_bytes;
    truncated_bytes_on_open = t.recovery.truncated_bytes;
    segment_path = Disk_segments.active_path t.segments;
  }

let save_keydir_snap (t : t) =
  if t.tiered && not t.fenced && not t.closed then
    try
      Disk_keydir_snap.write_from_tables ~dir:(Disk_segments.dir t.segments) ~lineage:t.lineage ~stream:t.stream
        ~snap_lsn:t.committed_lsn ~snap_crc:t.last_chain_crc ~total_records:(Disk_segments.total_records t.segments)
        ~has_bounded_validity:!(t.has_bounded_validity) ~has_dependencies:(Disk_segments.has_dependencies t.segments)
        ~extents:(Disk_segments.extents t.segments) ~seg_tails:(Disk_segments.seg_tails t.segments)
        ~active_fenceposts:(Disk_segments.active_fence t.segments)
        ~keydir:t.keydir ~retracts_by_target:t.retracts_by_target ~retry_order:t.retry_order
        ~retry_lookup:(fun id -> Option.map (fun (pd, (r : receipt)) -> (pd, r.epoch, r.lsn, r.rev, r.commit_ts_ms)) (Hashtbl.find_opt t.retry_table id))
    with _ -> ()

let close (t : t) =
  if not t.closed then (
    save_keydir_snap t;
    Disk_segments.close t.segments;
    t.closed <- true;
    Store_lock.release t.lock)
