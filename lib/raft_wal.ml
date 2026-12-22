(* Pure OCaml durable Raft WAL with CRC32C framing and fail-closed recovery. *)

open Disk_io
open Raft_core
open Raft_wal_codec

let state_file = "raft_state.rcl"
let log_file = "raft_log.rcl"

type t = {
  dir : string;
  mutable hs : hard_state;
  mutable cs : conf_state;
  mutable snap : snapshot_meta option;
  mutable first_idx : index;
  mutable entries : entry list;
  mutable log_fd : Unix.file_descr;
  mutable closed : bool;
}

let empty_cs voters =
  { voters; learners = []; voters_outgoing = []; learners_next = []; auto_leave = false }

let write_atomic ~dir ~name data ~sync =
  let tmp = Filename.concat dir (name ^ ".tmp") in
  let dst = Filename.concat dir name in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        write_all fd data 0 (Bytes.length data);
        if sync then fsync_fd fd);
    Unix.rename tmp dst;
    if sync then fsync_dir dir;
    Ok ()
  with Unix.Unix_error (e, fn, _) ->
    (try Unix.unlink tmp with Unix.Unix_error _ -> ());
    Error (Printf.sprintf "raft_wal(%s): %s" fn (Unix.error_message e))

let rewrite_log_file ~dir entries ~sync =
  let b = Buffer.create 256 in
  Buffer.add_string b log_magic;
  List.iter (fun e -> Buffer.add_bytes b (frame_entry e)) entries;
  write_atomic ~dir ~name:log_file (Buffer.to_bytes b) ~sync

let read_file_bytes path =
  let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let sz = (Unix.fstat fd).Unix.st_size in
      let b = Bytes.create sz in
      if not (read_exact_fd fd b 0 sz) then failwith ("short read on " ^ path);
      b)

let open_wal ~dir ~initial_voters () =
  match mkdir_p dir with
  | Error e -> Error e
  | Ok () -> (
      let sp = Filename.concat dir state_file and lp = Filename.concat dir log_file in
      let has_s = Sys.file_exists sp and has_l = Sys.file_exists lp in
      if has_s <> has_l then Error "incomplete raft WAL: missing state or log file"
      else if not has_s then
        let hs = { term = 0L; vote = None; commit = 0L } in
        let cs = empty_cs initial_voters in
        match write_atomic ~dir ~name:state_file (encode_state hs cs 1L None) ~sync:true with
        | Error e -> Error e
        | Ok () -> (
            match rewrite_log_file ~dir [] ~sync:true with
            | Error e -> Error e
            | Ok () ->
                let log_fd = Unix.openfile lp [ Unix.O_RDWR; Unix.O_APPEND ] 0o644 in
                Ok { dir; hs; cs; snap = None; first_idx = 1L; entries = []; log_fd; closed = false })
      else
        try
          match decode_state (read_file_bytes sp) with
          | Error e -> Error e
          | Ok (hs, cs, first_idx, snap) -> (
              let lfd = Unix.openfile lp [ Unix.O_RDWR ] 0o644 in
              match scan_log lfd ~commit_idx:hs.commit with
              | Error e ->
                  Unix.close lfd;
                  Error e
              | Ok (entries, valid_end, truncated) ->
                  if truncated then (
                    ftruncate_fd lfd valid_end;
                    fsync_fd lfd);
                  ignore (Unix.lseek lfd 0 Unix.SEEK_END);
                  let entries = List.filter (fun (e : entry) -> e.index >= first_idx) entries in
                  Ok { dir; hs; cs; snap; first_idx; entries; log_fd = lfd; closed = false })
        with
        | Failure msg -> Error msg
        | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e))

let hard_state t = t.hs
let conf_state t = t.cs
let snapshot_meta t = t.snap
let first_index t = t.first_idx

let last_index t =
  match List.rev t.entries with
  | (e : entry) :: _ -> e.index
  | [] -> ( match t.snap with Some s -> s.index | None -> Int64.pred t.first_idx )

let term_at t idx =
  match t.snap with
  | Some s when idx = s.index -> Ok s.term
  | Some s when idx < s.index -> Error Compacted
  | _ ->
      if idx = 0L then Ok 0L
      else if idx < t.first_idx then Error Compacted
      else
        match List.find_opt (fun (e : entry) -> e.index = idx) t.entries with
        | Some e -> Ok e.term
        | None -> Error Unavailable

let log_view t : log_view =
  {
    initial_state = (fun () -> Ok (t.hs, t.cs));
    entries =
      (fun ~lo ~hi ~max_bytes ->
        if lo < t.first_idx then Error Compacted
        else
          let rec take acc bytes = function
            | [] -> Ok (List.rev acc)
            | (e : entry) :: rest ->
                if e.index < lo then take acc bytes rest
                else if e.index >= hi then Ok (List.rev acc)
                else
                  let sz =
                    match e.kind with Normal s -> String.length s + 32 | Conf_change _ -> 128
                  in
                  if acc <> [] && bytes + sz > max_bytes then Ok (List.rev acc)
                  else take (e :: acc) (bytes + sz) rest
          in
          take [] 0 t.entries);
    term = (fun idx -> term_at t idx);
    first_index = (fun () -> Ok t.first_idx);
    last_index = (fun () -> Ok (last_index t));
    snapshot_meta =
      (fun ~request_index ~to_node:_ ->
        match t.snap with
        | Some s when s.index >= request_index -> Ok s
        | _ -> Error Snapshot_temporarily_unavailable);
  }

let reopen_log t =
  (try Unix.close t.log_fd with Unix.Unix_error _ -> ());
  let fd = Unix.openfile (Filename.concat t.dir log_file) [ Unix.O_RDWR ] 0o644 in
  ignore (Unix.lseek fd 0 Unix.SEEK_END);
  t.log_fd <- fd

let persist t ~hard_state ~entries ~snapshot ~conf_state ~sync =
  if t.closed then Error "raft WAL closed"
  else
    let need_rewrite = ref false in
    let next_snap = match snapshot with Some s -> Some s | None -> t.snap in
    let next_first =
      match snapshot with
      | Some s ->
          need_rewrite := true;
          Int64.succ s.index
      | None -> t.first_idx
    in
    let next_cs =
      match (conf_state, snapshot) with
      | Some cs, _ -> cs
      | None, Some s -> s.conf_state
      | None, None -> t.cs
    in
    let next_hs = Option.value hard_state ~default:t.hs in
    let next_entries =
      let base = List.filter (fun (e : entry) -> e.index >= next_first) t.entries in
      match entries with
      | [] -> base
      | (first : entry) :: _ ->
          if List.exists (fun (e : entry) -> e.index >= first.index) base then
            need_rewrite := true;
          List.filter (fun (e : entry) -> e.index < first.index) base @ entries
    in
    let log_res =
      if !need_rewrite then
        match rewrite_log_file ~dir:t.dir next_entries ~sync with
        | Error e -> Error e
        | Ok () ->
            reopen_log t;
            Ok ()
      else if entries = [] then Ok ()
      else
        try
          let b = Buffer.create 128 in
          List.iter (fun e -> Buffer.add_bytes b (frame_entry e)) entries;
          let raw = Buffer.to_bytes b in
          write_all t.log_fd raw 0 (Bytes.length raw);
          if sync then fsync_fd t.log_fd;
          Ok ()
        with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
    in
    match log_res with
    | Error e -> Error e
    | Ok () ->
        let state_changed = hard_state <> None || snapshot <> None || conf_state <> None in
        let state_res =
          if state_changed then
            write_atomic ~dir:t.dir ~name:state_file
              (encode_state next_hs next_cs next_first next_snap)
              ~sync
          else Ok ()
        in
        (match state_res with
        | Error e -> Error e
        | Ok () ->
            t.hs <- next_hs;
            t.cs <- next_cs;
            t.snap <- next_snap;
            t.first_idx <- next_first;
            t.entries <- next_entries;
            let li = last_index t in
            let lt = match term_at t li with Ok tm -> tm | Error _ -> 0L in
            Ok (li, lt))

let compact t ~(snapshot : snapshot_meta) =
  if t.closed then Error "raft WAL closed"
  else if snapshot.index < t.first_idx then Ok ()
  else
    let next_first = Int64.succ snapshot.index in
    let next_entries = List.filter (fun (e : entry) -> e.index >= next_first) t.entries in
    (* Write raft_state.rcl BEFORE trimming raft_log.rcl so SIGKILL between the
       two renames never leaves state pointing at an older snapshot while
       committed entries above that snapshot have already been pruned. *)
    match
      write_atomic ~dir:t.dir ~name:state_file
        (encode_state t.hs snapshot.conf_state next_first (Some snapshot))
        ~sync:true
    with
    | Error e -> Error e
    | Ok () -> (
        match rewrite_log_file ~dir:t.dir next_entries ~sync:true with
        | Error e -> Error e
        | Ok () ->
            reopen_log t;
            t.snap <- Some snapshot;
            t.cs <- snapshot.conf_state;
            t.first_idx <- next_first;
            t.entries <- next_entries;
            Ok ())

let close t =
  if not t.closed then (
    t.closed <- true;
    try Unix.close t.log_fd with Unix.Unix_error _ -> ())
