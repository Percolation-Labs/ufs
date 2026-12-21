open Disk_io
open Disk_meta
(* Durable single-node on-disk record store (UFS-DURABLE-1 / UFS-COMMIT-1). *)

let segment_magic = "RCL1\000\001\000\000"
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
  refs : Frame.ref_edge list;
  payload : string;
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
  dir : string;
  meta_path : string;
  segment_path : string;
  lineage : string;
  stream : string;
  epoch : int64;
  max_bytes : int option;
  seg_fd : Unix.file_descr;
  owner_pid : int;
  lock : Store_lock.t;
  mutable fenced : bool;
  mutable closed : bool;
  mutable committed_lsn : int64;
  mutable last_chain_crc : int32;
  mutable disk_bytes : int;
  recovery : recovery_report;
  frames : Frame.t Dynarray.t;
  keydir : (string, Frame.t) Hashtbl.t;
  lsn_index : (int64, Frame.t) Hashtbl.t;
  retracts_by_target : (int64, Frame.t list) Hashtbl.t;
  retry_table : (string, string * receipt) Hashtbl.t;
}

(* --- Low-level EINTR-safe POSIX I/O helpers --- *)

(* --- Buffered sequential file reader --- *)

module Reader = struct
  type t = {
    fd : Unix.file_descr;
    buf : bytes;
    mutable pos : int;
    mutable len : int;
  }

  let create ?(cap = 65536) (fd : Unix.file_descr) : t =
    { fd; buf = Bytes.create cap; pos = 0; len = 0 }

  let rec refill (r : t) : int =
    match Unix.read r.fd r.buf 0 (Bytes.length r.buf) with
    | n ->
        r.pos <- 0;
        r.len <- n;
        n
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> refill r

  let read_exact (r : t) (dst : bytes) (dst_ofs : int) (count : int) : bool =
    let rec loop ofs rem =
      if rem = 0 then true
      else
        let avail = r.len - r.pos in
        if avail > 0 then (
          let take = Int.min avail rem in
          Bytes.blit r.buf r.pos dst ofs take;
          r.pos <- r.pos + take;
          loop (ofs + take) (rem - take))
        else match refill r with 0 -> false | _ -> loop ofs rem
    in
    loop dst_ofs count
end

(* --- Lineage UUID generation (16 random bytes as 32 hex chars) --- *)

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
    ~key:f.Frame.key ~kind:f.Frame.kind ~refs:f.Frame.refs
    ~payload:f.Frame.payload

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

let index_committed_frame ~stream ~frames ~keydir ~lsn_index ~retracts_by_target
    ~retry_table (f : Frame.t) (pdigest : string) (rcpt : receipt) : unit =
  Dynarray.add_last frames f;
  let ckey =
    Frame.composite_key ~stream ~entity_type:f.Frame.entity_type
      ~key:f.Frame.key
  in
  Hashtbl.replace keydir ckey f;
  Hashtbl.replace lsn_index f.Frame.lsn f;
  (match f.Frame.kind with
  | Frame.Retract target_lsn ->
      let existing =
        match Hashtbl.find_opt retracts_by_target target_lsn with
        | Some xs -> xs
        | None -> []
      in
      Hashtbl.replace retracts_by_target target_lsn (f :: existing)
  | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ());
  if f.Frame.request_id <> "" then
    Hashtbl.replace retry_table f.Frame.request_id (pdigest, rcpt)

(* --- Store open & crash / torn-tail recovery --- *)

let file_exists = Sys.file_exists

let metadata_for_open dir ?max_bytes ?stream () =
  let meta_path = Filename.concat dir meta_filename in
  let segment_path = Filename.concat dir segment_filename in
  let existing = file_exists meta_path in
  if
    (not existing) && file_exists segment_path
    && (Unix.stat segment_path).Unix.st_size > 0
  then failwith "missing metadata for existing segment";
  let m =
    if existing then
      match read_meta meta_path with Ok m -> m | Error e -> failwith e
    else
      {
        lineage = generate_lineage ();
        stream = Option.value ~default:default_stream stream;
        epoch = 1L;
        committed_lsn = 0L;
        committed_bytes = Some header_len;
        max_bytes;
      }
  in
  (match stream with
  | Some s when s <> m.stream -> failwith "stream mismatch"
  | _ -> ());
  if existing && not (file_exists segment_path) then
    failwith "missing committed segment";
  ( {
      m with
      max_bytes = (match max_bytes with None -> m.max_bytes | some -> some);
    },
    existing )

let recovered_report (r : Disk_recovery.recovered) =
  {
    recovered_records = List.length r.frames;
    recovered_lsn = r.last_lsn;
    truncated_bytes = r.truncated_bytes;
    valid_end_offset = r.end_offset;
  }

let recovered_handle dir lock fd (m : Disk_meta.t) (r : Disk_recovery.recovered)
    =
  {
    dir;
    meta_path = Filename.concat dir meta_filename;
    segment_path = Filename.concat dir segment_filename;
    lineage = m.lineage;
    stream = m.stream;
    epoch = m.epoch;
    max_bytes = m.max_bytes;
    seg_fd = fd;
    owner_pid = Unix.getpid ();
    lock;
    fenced = false;
    closed = false;
    committed_lsn = r.last_lsn;
    last_chain_crc = r.last_crc;
    disk_bytes = r.end_offset;
    recovery = recovered_report r;
    frames = Dynarray.create ();
    keydir = Hashtbl.create 256;
    lsn_index = Hashtbl.create 256;
    retry_table = Hashtbl.create 256;
    retracts_by_target = Hashtbl.create 256;
  }

let restore_index (t : t) frames =
  List.iter
    (fun f ->
      index_committed_frame ~stream:t.stream ~frames:t.frames ~keydir:t.keydir
        ~lsn_index:t.lsn_index ~retry_table:t.retry_table
        ~retracts_by_target:t.retracts_by_target f
        (payload_digest_of_frame f)
        (receipt_of_frame f))
    frames

let initialize dir ?max_bytes ?stream lock =
  let m, existing = metadata_for_open dir ?max_bytes ?stream () in
  let segment_path = Filename.concat dir segment_filename in
  let fd = Unix.openfile segment_path [ Unix.O_RDWR; Unix.O_CREAT ] 0o644 in
  try
    if not existing then (
      write_all fd (Bytes.of_string segment_magic) 0 header_len;
      fsync_fd fd;
      fsync_dir dir);
    let r =
      match Disk_recovery.recover ~fd m with Ok r -> r | Error e -> failwith e
    in
    let m =
      { m with committed_lsn = r.last_lsn; committed_bytes = Some r.end_offset }
    in
    (match
       write_meta_atomic ~dir ~meta_path:(Filename.concat dir meta_filename) m
     with
    | Ok () -> ()
    | Error e -> failwith e);
    let t = recovered_handle dir lock fd m r in
    restore_index t r.frames;
    t
  with e ->
    (try Unix.close fd with Unix.Unix_error _ -> ());
    raise e

let open_store ~dir ?max_bytes ?stream () =
  match max_bytes with
  | Some n when n < 0 -> Error "negative max_bytes"
  | _ -> (
      match mkdir_p dir with
      | Error e -> Error e
      | Ok () -> (
          match Store_lock.acquire ~dir with
          | Error e -> Error e
          | Ok lock -> (
              try Ok (initialize dir ?max_bytes ?stream lock) with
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

let append_batch (t : t) (inputs : append_input list) : append_outcome list =
  match inputs with
  | [] -> []
  | _ -> (
      if t.fenced || t.owner_pid <> Unix.getpid () then
        List.map
          (fun (i : append_input) ->
            Unresolved
              {
                request_id = i.request_id;
                reason = "store fenced; reopen required";
              })
          inputs
      else if t.closed then List.map (fun _ -> Rejected "store_closed") inputs
      else
        let stage_lsn = ref t.committed_lsn in
        let stage_crc = ref t.last_chain_crc in
        let stage_keydir : (string, Frame.t) Hashtbl.t = Hashtbl.create 16 in
        let stage_retry : (string, string * receipt) Hashtbl.t =
          Hashtbl.create 16
        in
        let staged_rev : staged_entry list ref = ref [] in
        let total_new_bytes = ref 0 in
        let plan_one (inp : append_input) : planned_slot =
          let pdigest =
            Frame.payload_digest ~valid_from_ms:inp.valid_from_ms
              ~valid_to_ms:inp.valid_to_ms ~entity_type:inp.entity_type
              ~key:inp.key ~kind:inp.kind ~refs:inp.refs ~payload:inp.payload
          in
          let check_existing =
            if inp.request_id = "" then None
            else Hashtbl.find_opt t.retry_table inp.request_id
          in
          match check_existing with
          | Some (orig_digest, orig_rcpt) ->
              if String.equal orig_digest pdigest then
                Existing_dedup { orig_rcpt with deduplicated = true }
              else Fixed_reject "request_id payload conflict"
          | None -> (
              let check_staged =
                if inp.request_id = "" then None
                else Hashtbl.find_opt stage_retry inp.request_id
              in
              match check_staged with
              | Some (orig_digest, orig_rcpt) ->
                  if String.equal orig_digest pdigest then
                    Staged_dedup
                      {
                        request_id = inp.request_id;
                        receipt = { orig_rcpt with deduplicated = true };
                      }
                  else Fixed_reject "request_id payload conflict"
              | None ->
                  let ckey =
                    Frame.composite_key ~stream:t.stream
                      ~entity_type:inp.entity_type ~key:inp.key
                  in
                  let prev_frame =
                    match Hashtbl.find_opt stage_keydir ckey with
                    | Some _ as found -> found
                    | None -> Hashtbl.find_opt t.keydir ckey
                  in
                  let prev_key_lsn, rev =
                    match prev_frame with
                    | None -> (None, 1L)
                    | Some pf -> (Some pf.Frame.lsn, Int64.succ pf.Frame.rev)
                  in
                  let next_lsn = Int64.succ !stage_lsn in
                  let frame =
                    Frame.make ~lineage:t.lineage ~stream:t.stream
                      ~epoch:t.epoch ~lsn:next_lsn ~request_id:inp.request_id
                      ~prev_key_lsn ~rev ~commit_ts_ms:inp.commit_ts_ms
                      ~valid_from_ms:inp.valid_from_ms
                      ?valid_to_ms:inp.valid_to_ms ~entity_type:inp.entity_type
                      ~key:inp.key ~kind:inp.kind ~refs:inp.refs
                      ~prev_frame_crc:!stage_crc inp.payload
                  in
                  let rec_bytes = Frame.encode_record frame in
                  let rec_len = String.length rec_bytes in
                  if rec_len = 0 || rec_len > max_record_bytes then
                    Fixed_reject "record_too_large"
                  else (
                    stage_lsn := next_lsn;
                    stage_crc := frame.Frame.chain_crc;
                    Hashtbl.replace stage_keydir ckey frame;
                    let rcpt =
                      {
                        lineage = t.lineage;
                        stream = t.stream;
                        epoch = t.epoch;
                        lsn = next_lsn;
                        rev;
                        commit_ts_ms = inp.commit_ts_ms;
                        deduplicated = false;
                      }
                    in
                    if inp.request_id <> "" then
                      Hashtbl.replace stage_retry inp.request_id (pdigest, rcpt);
                    staged_rev :=
                      { frame; rec_bytes; pdigest; receipt = rcpt }
                      :: !staged_rev;
                    total_new_bytes := !total_new_bytes + 8 + rec_len;
                    Staged_new { request_id = inp.request_id; receipt = rcpt }))
        in
        let planned = List.map plan_one inputs in
        let staged = List.rev !staged_rev in
        match staged with
        | [] ->
            List.map
              (function
                | Existing_dedup r -> Committed r
                | Fixed_reject msg -> Rejected msg
                | Staged_new { receipt; _ } | Staged_dedup { receipt; _ } ->
                    Committed receipt)
              planned
        | _ -> (
            let needed = !total_new_bytes in
            let exceeds_capacity =
              match t.max_bytes with
              | None -> false
              | Some limit -> t.disk_bytes + needed > limit
            in
            if exceeds_capacity then
              List.map
                (function
                  | Existing_dedup r -> Committed r
                  | Fixed_reject msg -> Rejected msg
                  | Staged_new _ | Staged_dedup _ -> Rejected "storage_full")
                planned
            else
              let buf = Bytes.create needed in
              let pos = ref 0 in
              List.iter
                (fun entry ->
                  let rec_len = String.length entry.rec_bytes in
                  let start = !pos in
                  Bytes.set_int32_be buf start (Int32.of_int rec_len);
                  Bytes.blit_string entry.rec_bytes 0 buf (start + 4) rec_len;
                  let crc_input = Bytes.sub_string buf start (4 + rec_len) in
                  let entry_crc = Crc.crc32c crc_input in
                  Bytes.set_int32_be buf (start + 4 + rec_len) entry_crc;
                  pos := start + 8 + rec_len)
                staged;
              let prev_offset = t.disk_bytes in
              let io_res =
                try
                  ignore (Unix.lseek t.seg_fd prev_offset Unix.SEEK_SET);
                  write_all t.seg_fd buf 0 needed;
                  fsync_fd t.seg_fd;
                  (match
                     write_meta_atomic ~dir:t.dir ~meta_path:t.meta_path
                       {
                         lineage = t.lineage;
                         stream = t.stream;
                         epoch = t.epoch;
                         max_bytes = t.max_bytes;
                         committed_lsn = !stage_lsn;
                         committed_bytes = Some (prev_offset + needed);
                       }
                   with
                  | Ok () -> ()
                  | Error e -> failwith e);
                  Ok ()
                with e ->
                  t.fenced <- true;
                  Error (Printexc.to_string e)
              in
              match io_res with
              | Error reason ->
                  List.map
                    (function
                      | Existing_dedup r -> Committed r
                      | Fixed_reject msg -> Rejected msg
                      | Staged_new { request_id; _ }
                      | Staged_dedup { request_id; _ } ->
                          Unresolved { request_id; reason })
                    planned
              | Ok () ->
                  (* Durability boundary crossed: publish to in-memory state. *)
                  List.iter
                    (fun entry ->
                      t.committed_lsn <- entry.frame.Frame.lsn;
                      t.last_chain_crc <- entry.frame.Frame.chain_crc;
                      index_committed_frame ~stream:t.stream ~frames:t.frames
                        ~keydir:t.keydir ~lsn_index:t.lsn_index
                        ~retracts_by_target:t.retracts_by_target
                        ~retry_table:t.retry_table entry.frame entry.pdigest
                        entry.receipt)
                    staged;
                  t.disk_bytes <- prev_offset + needed;
                  List.map
                    (function
                      | Existing_dedup r
                      | Staged_new { receipt = r; _ }
                      | Staged_dedup { receipt = r; _ } ->
                          Committed r
                      | Fixed_reject msg -> Rejected msg)
                    planned))

let append (t : t) (inp : append_input) : append_outcome =
  match append_batch t [ inp ] with
  | [ outcome ] -> outcome
  | _ -> Rejected "internal_error"

(* --- Read & Integrity APIs --- *)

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
                match Hashtbl.find_opt t.lsn_index prev_lsn with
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
            match Hashtbl.find_opt t.lsn_index prev_lsn with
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

let committed_frames (t : t) : Frame.t list = Dynarray.to_list t.frames

let replay (t : t) ~after_lsn ~limit : Frame.t list =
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

let verify_disk (t : t) : (int * int64 * string, string) result =
  if t.fenced || t.owner_pid <> Unix.getpid () then
    Error "store fenced; reopen required"
  else
    try
      let fd = Unix.openfile t.segment_path [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () ->
          let file_size = (Unix.fstat fd).Unix.st_size in
          if file_size < header_len then
            Error
              (Printf.sprintf "segment too small (%d bytes < %d)" file_size
                 header_len)
          else
            let r = Reader.create fd in
            let hdr = Bytes.create header_len in
            if
              (not (Reader.read_exact r hdr 0 header_len))
              || not (String.equal (Bytes.unsafe_to_string hdr) segment_magic)
            then Error "invalid segment magic header"
            else
              let len_buf = Bytes.create 4 in
              let crc_buf = Bytes.create 4 in
              let max_len_i32 = Int32.of_int max_record_bytes in
              let rec scan offset count prev_crc last_lsn parts_rev =
                if offset = file_size then
                  let digest_hex = Crc.blake2b_256_hex (List.rev parts_rev) in
                  Ok (count, last_lsn, digest_hex)
                else
                  let remaining = file_size - offset in
                  if remaining < 4 then
                    Error
                      (Printf.sprintf "truncated length prefix at offset %d"
                         offset)
                  else if not (Reader.read_exact r len_buf 0 4) then
                    Error
                      (Printf.sprintf "short read on length prefix at offset %d"
                         offset)
                  else
                    let raw_len = Bytes.get_int32_be len_buf 0 in
                    if
                      Int32.compare raw_len 0l <= 0
                      || Int32.compare raw_len max_len_i32 > 0
                    then
                      Error
                        (Printf.sprintf "invalid record length %ld at offset %d"
                           raw_len offset)
                    else
                      let rec_len = Int32.to_int raw_len in
                      if remaining < 4 + rec_len + 4 then
                        Error
                          (Printf.sprintf
                             "truncated record at offset %d (need %d bytes, \
                              have %d)"
                             offset (8 + rec_len) remaining)
                      else
                        let entry_buf = Bytes.create (4 + rec_len) in
                        Bytes.blit len_buf 0 entry_buf 0 4;
                        if not (Reader.read_exact r entry_buf 4 rec_len) then
                          Error
                            (Printf.sprintf
                               "short read on record payload at offset %d"
                               offset)
                        else if not (Reader.read_exact r crc_buf 0 4) then
                          Error
                            (Printf.sprintf
                               "short read on entry crc at offset %d" offset)
                        else
                          let stored_crc = Bytes.get_int32_be crc_buf 0 in
                          let computed_crc =
                            Crc.crc32c (Bytes.unsafe_to_string entry_buf)
                          in
                          if stored_crc <> computed_crc then
                            Error
                              (Printf.sprintf
                                 "entry CRC32C mismatch at offset %d \
                                  (stored=%08lx computed=%08lx)"
                                 offset stored_crc computed_crc)
                          else
                            let rec_bytes =
                              Bytes.sub_string entry_buf 4 rec_len
                            in
                            match Frame.decode_record rec_bytes with
                            | Error msg ->
                                Error
                                  (Printf.sprintf
                                     "decode_record error at offset %d: %s"
                                     offset msg)
                            | Ok frame ->
                                if
                                  not
                                    (Frame.verify ~expected_prev_crc:prev_crc
                                       frame)
                                then
                                  Error
                                    (Printf.sprintf
                                       "frame CRC chain verification failed at \
                                        lsn %Ld"
                                       frame.Frame.lsn)
                                else if
                                  Int64.compare frame.Frame.lsn last_lsn <= 0
                                then
                                  Error
                                    (Printf.sprintf
                                       "non-monotonic lsn %Ld after %Ld"
                                       frame.Frame.lsn last_lsn)
                                else if
                                  not
                                    (String.equal frame.Frame.lineage t.lineage)
                                then
                                  Error
                                    (Printf.sprintf
                                       "lineage mismatch at lsn %Ld"
                                       frame.Frame.lsn)
                                else if
                                  not (String.equal frame.Frame.stream t.stream)
                                then
                                  Error
                                    (Printf.sprintf "stream mismatch at lsn %Ld"
                                       frame.Frame.lsn)
                                else
                                  scan
                                    (offset + 8 + rec_len)
                                    (count + 1) frame.Frame.chain_crc
                                    frame.Frame.lsn
                                    (Frame.digest_material frame :: parts_rev)
              in
              scan header_len 0 0l 0L [])
    with Unix.Unix_error (err, fn, _) ->
      Error (Printf.sprintf "verify_disk(%s): %s" fn (Unix.error_message err))

let recovery_report (t : t) : recovery_report = t.recovery

let stats (t : t) : stats =
  {
    lineage = t.lineage;
    stream = t.stream;
    epoch = t.epoch;
    committed_lsn = t.committed_lsn;
    record_count = Dynarray.length t.frames;
    disk_bytes = t.disk_bytes;
    truncated_bytes_on_open = t.recovery.truncated_bytes;
    segment_path = t.segment_path;
  }

let close (t : t) =
  if not t.closed then (
    t.closed <- true;
    Fun.protect
      ~finally:(fun () -> Store_lock.release t.lock)
      (fun () -> Unix.close t.seg_fd))
