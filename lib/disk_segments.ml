open Disk_io

type t = {
  dir : string;
  limit : int;
  mutable meta : Disk_meta.t;
  mutable groups : Frame.t list list;
  mutable indexes : Disk_segment_index.t list;
  mutable dependencies : bool;
}

let depends (f : Frame.t) =
  f.refs <> [] || match f.kind with Frame.Retract _ -> true | _ -> false

let name id = Printf.sprintf "seg-%08d.rcl" id
let path t id = Filename.concat t.dir (name id)

let sizes m =
  match m.Disk_meta.segments with
  | [] -> [ Option.get m.committed_bytes ]
  | xs -> xs

let bytes t = Option.get t.meta.committed_bytes
let active_path t = path t (List.length (sizes t.meta))
let checked = function Ok x -> x | Error e -> failwith e

let descriptor file flags f =
  let fd = Unix.openfile file flags 0o644 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

let scan_files = Disk_recovery.scan_files

let indexes ?(cached = []) dir extents groups =
  List.mapi
    (fun i frames ->
      if i < List.length cached then List.nth cached i
      else
        Disk_segment_index.build ~id:(i + 1) ~bytes:(List.nth extents i) frames)
    (List.filteri (fun i _ -> i < List.length groups - 1) groups)
  |> List.map (fun (expected : Disk_segment_index.t) ->
      if expected.id <= List.length cached then expected
      else
        match Disk_segment_index.read ~dir ~id:expected.id with
        | Ok actual when actual = expected -> actual
        | _ ->
            Disk_segment_index.write ~dir expected;
            expected)

let truncate_tails dir results =
  List.iteri
    (fun i (r : Disk_recovery.recovered) ->
      if r.truncated_bytes > 0 then
        descriptor
          (Filename.concat dir (name (i + 1)))
          [ Unix.O_RDWR ]
          (fun fd ->
            ftruncate_fd fd r.end_offset;
            fsync_fd fd))
    results

let recovery_report t results (last : Disk_recovery.recovered) groups =
  {
    last with
    frames = List.concat groups;
    end_offset = bytes t;
    truncated_bytes =
      List.fold_left
        (fun n (r : Disk_recovery.recovered) -> n + r.truncated_bytes)
        0 results;
  }

let initialize_segment dir existing =
  if not existing then
    descriptor
      (Filename.concat dir (name 1))
      [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ]
      (fun fd ->
        write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8;
        fsync_fd fd)

let open_files ~dir ~max_segment_bytes ~existing m =
  if max_segment_bytes < 8 then
    invalid_arg "max_segment_bytes must be at least 8";
  initialize_segment dir existing;
  let results = scan_files dir m in
  let extents =
    List.map (fun (r : Disk_recovery.recovered) -> r.end_offset) results
  in
  let groups =
    List.map (fun (r : Disk_recovery.recovered) -> r.frames) results
  in
  truncate_tails dir results;
  let last = List.hd (List.rev results) in
  let meta =
    {
      m with
      committed_bytes = Some (List.fold_left ( + ) 0 extents);
      committed_lsn = last.last_lsn;
      segments = extents;
    }
  in
  checked
    (Disk_meta.write_meta_atomic ~dir
       ~meta_path:(Filename.concat dir "meta.rcl")
       meta);
  let t =
    {
      dir;
      limit = max_segment_bytes;
      meta;
      groups;
      indexes = indexes dir extents groups;
      dependencies = List.exists (List.exists depends) groups;
    }
  in
  let recovered = recovery_report t results last groups in
  (t, recovered)

let sealed t = t.indexes

let split t buffer frames =
  let extents = sizes t.meta in
  let id = ref (List.length extents)
  and offset = ref (List.hd (List.rev extents)) in
  let pos = ref 0 and chunks = ref [] in
  List.iter
    (fun f ->
      let length = Int32.to_int (Bytes.get_int32_be buffer !pos) + 8 in
      if !offset > 8 && length > t.limit - !offset then (
        incr id;
        offset := 8);
      chunks := (!id, !offset, Bytes.sub buffer !pos length, f) :: !chunks;
      offset := !offset + length;
      pos := !pos + length)
    frames;
  List.rev !chunks

let write_group t id chunks =
  let is_new = id > List.length (sizes t.meta) in
  let flags =
    if is_new then [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ]
    else [ Unix.O_RDWR ]
  in
  descriptor (path t id) flags (fun fd ->
      if is_new then write_all fd (Bytes.of_string "RCL1\000\001\000\000") 0 8;
      List.iter
        (fun (_, offset, data, _) ->
          ignore (Unix.lseek fd offset Unix.SEEK_SET);
          write_all fd data 0 (Bytes.length data))
        chunks;
      fsync_fd fd)

let write_chunks t chunks =
  let rec take id acc = function
    | ((next, _, _, _) as chunk) :: rest when next = id ->
        take id (chunk :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  let rec loop = function
    | [] -> ()
    | (id, _, _, _) :: _ as rest ->
        let group, remaining = take id [] rest in
        write_group t id group;
        loop remaining
  in
  loop chunks;
  fsync_dir t.dir

let publish t meta =
  checked
    (Disk_meta.write_meta_atomic ~dir:t.dir
       ~meta_path:(Filename.concat t.dir "meta.rcl")
       meta)

let apply_chunks t chunks =
  let count =
    List.fold_left
      (fun n (id, _, _, _) -> max n id)
      (List.length t.groups) chunks
  in
  let added = Array.make count [] in
  let extents =
    Array.init count (fun i ->
        if i < List.length (sizes t.meta) then List.nth (sizes t.meta) i else 8)
  in
  List.iter
    (fun (id, offset, data, f) ->
      added.(id - 1) <- f :: added.(id - 1);
      extents.(id - 1) <- offset + Bytes.length data)
    chunks;
  let groups =
    Array.to_list
      (Array.mapi
         (fun i extra ->
           let old =
             if i < List.length t.groups then List.nth t.groups i else []
           in
           if extra = [] then old else old @ List.rev extra)
         added)
  and extents = Array.to_list extents in
  (groups, extents)

let append ?raft_cursor t buffer frames =
  let chunks = split t buffer frames in
  write_chunks t chunks;
  let groups, extents = apply_chunks t chunks in
  let index = indexes ~cached:t.indexes t.dir extents groups in
  let last = List.hd (List.rev frames) in
  let applied_raft_index, applied_raft_term =
    Option.value raft_cursor ~default:(t.meta.applied_raft_index, t.meta.applied_raft_term)
  in
  let meta =
    {
      t.meta with
      segments = extents;
      committed_bytes = Some (List.fold_left ( + ) 0 extents);
      committed_lsn = last.Frame.lsn;
      applied_raft_index;
      applied_raft_term;
    }
  in
  publish t meta;
  t.meta <- meta;
  t.groups <- groups;
  t.indexes <- index;
  t.dependencies <- t.dependencies || List.exists depends frames

let advance_raft_cursor t ~index ~term =
  let meta = { t.meta with applied_raft_index = index; applied_raft_term = term } in
  publish t meta;
  t.meta <- meta

let raft_cursor t = (t.meta.applied_raft_index, t.meta.applied_raft_term)
let extents t = sizes t.meta

let verify t =
  try
    Ok
      (List.concat_map
         (fun (r : Disk_recovery.recovered) -> r.frames)
         (scan_files t.dir t.meta))
  with
  | Failure e -> Error e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let frames t ~segment =
  try
    if segment < 1 || segment >= List.length t.groups then
      Error "unknown or active segment"
    else
      let start_lsn, start_crc =
        if segment = 1 then (0L, 0l)
        else
          let f = List.hd (List.rev (List.nth t.groups (segment - 2))) in
          (f.Frame.lsn, f.chain_crc)
      in
      let extent = List.nth (sizes t.meta) (segment - 1) in
      let r =
        descriptor (path t segment) [ Unix.O_RDONLY ] (fun fd ->
            checked
              (Disk_recovery.scan ~fd ~start_lsn ~start_crc
                 { t.meta with committed_bytes = Some extent }))
      in
      let expected =
        Disk_segment_index.build ~id:segment ~bytes:r.end_offset r.frames
      in
      let pinned = List.nth t.indexes (segment - 1) in
      match Disk_segment_index.read ~dir:t.dir ~id:segment with
      | Ok index when index = expected && index = pinned -> Ok r.frames
      | _ -> Error "sealed index mismatch"
  with
  | Failure e -> Error e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let candidates t ~valid_at =
  if t.dependencies then List.concat t.groups
  else
    List.mapi
      (fun i frames ->
        if
          i = List.length t.groups - 1
          || Disk_segment_index.may_contain ~valid_at (List.nth t.indexes i)
        then frames
        else [])
      t.groups
    |> List.concat

let header_bytes t lengths =
  let offset = ref (List.hd (List.rev (sizes t.meta))) and overhead = ref 0 in
  List.iter
    (fun n ->
      if !offset > 8 && n > t.limit - !offset then (
        offset := 8;
        overhead := !overhead + 8);
      offset := !offset + n)
    lengths;
  !overhead

let max_segment_bytes t = t.limit
