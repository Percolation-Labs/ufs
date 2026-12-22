(* Durable Raft auxiliary files: snapshot manifest, persisted peer table,
   and bounded in-memory manifest cache. *)

let manifest_path dir =
  Filename.concat (Filename.concat dir "raft") "snapshot_manifest.rcl"

let peers_path dir =
  Filename.concat (Filename.concat dir "raft") "peers.rcl"

let write_atomic_file ~dir ~path raw =
  let tmp = path ^ ".tmp" in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        Disk_io.write_all fd (Bytes.unsafe_of_string raw) 0 (String.length raw);
        Disk_io.fsync_fd fd);
    Unix.rename tmp path;
    Disk_io.fsync_dir (Filename.concat dir "raft")
  with Unix.Unix_error _ -> (try Unix.unlink tmp with Unix.Unix_error _ -> ())

let read_file_opt path =
  if not (Sys.file_exists path) then None
  else
    try
      let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          let sz = (Unix.fstat fd).Unix.st_size in
          let b = Bytes.create sz in
          if Disk_io.read_exact_fd fd b 0 sz then Some (Bytes.unsafe_to_string b) else None)
    with Unix.Unix_error _ -> None

let save_manifest_file dir (m : Raft_snapshot.manifest) =
  write_atomic_file ~dir ~path:(manifest_path dir) (Raft_snapshot.encode_manifest m)

let load_manifest_file dir =
  match read_file_opt (manifest_path dir) with
  | None -> None
  | Some raw -> ( match Raft_snapshot.decode_manifest raw with Ok m -> Some m | Error _ -> None)

let max_cached_manifests = 8

let remember_manifest ~manifests ~order (m : Raft_snapshot.manifest) =
  if not (Hashtbl.mem manifests m.manifest_digest) then (
    Queue.push m.manifest_digest order;
    while Queue.length order > max_cached_manifests do
      let old = Queue.pop order in
      Hashtbl.remove manifests old
    done);
  Hashtbl.replace manifests m.manifest_digest m

let encode_peer_context ~host ~raft_port =
  match (host, raft_port) with
  | Some h, Some p when String.trim h <> "" && p > 0 && p <= 65535 ->
      Printf.sprintf "%s:%d" (String.trim h) p
  | _ -> ""

let parse_peer_context ctx =
  if ctx = "" then None
  else
    match String.rindex_opt ctx ':' with
    | None -> None
    | Some idx ->
        let host = String.sub ctx 0 idx in
        let port_s = String.sub ctx (idx + 1) (String.length ctx - idx - 1) in
        (match int_of_string_opt port_s with
        | Some port when host <> "" && port > 0 && port <= 65535 -> Some (host, port)
        | _ -> None)

let format_peer (p : Raft_transport.peer) = Printf.sprintf "%Ld@%s:%d" p.id p.host p.port

let parse_peer_line line =
  let s = String.trim line in
  if s = "" then None
  else
    match (String.index_opt s '@', String.rindex_opt s ':') with
    | Some at, Some col when at > 0 && col > at + 1 -> (
        let id_s = String.sub s 0 at in
        let host = String.sub s (at + 1) (col - at - 1) in
        let port_s = String.sub s (col + 1) (String.length s - col - 1) in
        match (Int64.of_string_opt id_s, int_of_string_opt port_s) with
        | Some id, Some port when id > 0L && host <> "" && port > 0 && port <= 65535 ->
            Some { Raft_transport.id; host; port }
        | _ -> None)
    | _ -> None

let save_peers_file dir (peers : Raft_transport.peer list) =
  let sorted =
    List.sort (fun (a : Raft_transport.peer) (b : Raft_transport.peer) -> Int64.compare a.id b.id) peers
  in
  let raw = String.concat "\n" (List.map format_peer sorted) ^ "\n" in
  write_atomic_file ~dir ~path:(peers_path dir) raw

let load_peers_file dir =
  match read_file_opt (peers_path dir) with
  | None -> None
  | Some raw ->
      let peers = String.split_on_char '\n' raw |> List.filter_map parse_peer_line in
      Some peers

let merge_startup_peers ~dir ~cli_peers ~(conf_state : Raft_core.conf_state) =
  let tbl = Hashtbl.create 16 in
  List.iter (fun (p : Raft_transport.peer) -> Hashtbl.replace tbl p.id p) cli_peers;
  (match load_peers_file dir with
  | None -> ()
  | Some saved ->
      List.iter (fun (p : Raft_transport.peer) -> Hashtbl.replace tbl p.id p) saved;
      let active = conf_state.voters @ conf_state.learners in
      if active <> [] then
        let stale =
          Hashtbl.fold (fun id _ acc -> if List.mem id active then acc else id :: acc) tbl []
        in
        List.iter (Hashtbl.remove tbl) stale);
  Hashtbl.fold (fun _ p acc -> p :: acc) tbl []
  |> List.sort (fun (a : Raft_transport.peer) (b : Raft_transport.peer) -> Int64.compare a.id b.id)
