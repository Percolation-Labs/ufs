(* Dedicated framed CRC32C TCP peer transport with per-peer sender threads. *)

open Raft_transport_wire

type peer = { id : Raft_core.node_id; host : string; port : int }
type fault_config = { blocked_peers : Raft_core.node_id list; drop_pct : int; dup_pct : int; delay_ms : int; paused : bool }
let default_faults = { blocked_peers = []; drop_pct = 0; dup_pct = 0; delay_ms = 0; paused = false }

type handlers = {
  on_message : Raft_core.message -> unit;
  on_manifest_req : digest:string -> (Raft_snapshot.manifest, string) result;
  on_chunk_req : segment:int -> offset:int -> length:int -> (string, string) result;
  on_forward_append : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
}

type peer_sender = {
  mutable peer : peer; mu : Mutex.t; cond : Condition.t; queue : string Queue.t;
  mutable ch : Raft_peer_sec.channel option; mutable connected_ip : Unix.inet_addr option;
  mutable reset_conn : bool; mutable removed : bool;
}

type t = {
  self_id : Raft_core.node_id; listen_fd : Unix.file_descr; bound_port : int;
  peer_sec : Raft_peer_sec.config option; mu : Mutex.t;
  peers : (Raft_core.node_id, peer) Hashtbl.t; senders : (Raft_core.node_id, peer_sender) Hashtbl.t;
  mutable faults : fault_config; rng : Random.State.t; stop_flag : bool ref;
}

let close_quiet fd = try Unix.close fd with Unix.Unix_error _ -> ()

let resolve_ipv4 host port =
  try Ok (Unix.inet_addr_of_string host)
  with Failure _ -> (
    match Unix.getaddrinfo host (string_of_int port) [ Unix.AI_FAMILY Unix.PF_INET; Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
    | { Unix.ai_addr = Unix.ADDR_INET (ip, _); _ } :: _ -> Ok ip | _ -> Error ("cannot resolve " ^ host))

let connect_peer ~timeout_s (p : peer) =
  match resolve_ipv4 p.host p.port with
  | Error e -> Error e
  | Ok addr ->
      let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      try
        Unix.setsockopt fd Unix.TCP_NODELAY true; Unix.setsockopt fd Unix.SO_KEEPALIVE true;
        Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout_s; Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout_s;
        Unix.connect fd (Unix.ADDR_INET (addr, p.port)); Ok (fd, addr)
      with exn -> close_quiet fd; Error (Printexc.to_string exn)

let drop_sender_fd s =
  match s.ch with
  | None -> ()
  | Some ch -> close_quiet (Raft_peer_sec.fd ch); s.ch <- None; s.connected_ip <- None

let fd_is_closed fd =
  match Unix.select [ fd ] [] [] 0.0 with _ :: _, _, _ -> true | _ -> false | exception _ -> true

let connect_channel ~peer_sec ~timeout_s (p : peer) =
  match connect_peer ~timeout_s p with
  | Error e -> Error e
  | Ok (fd, ip) -> (
      match peer_sec with
      | None -> Ok (Raft_peer_sec.wrap_plain fd, ip)
      | Some cfg -> (
          match Raft_peer_sec.handshake_client cfg ~expected_peer_id:p.id fd with
          | Ok ch -> Ok (ch, ip)
          | Error e -> close_quiet fd; Error e))

let send_raw_to_peer ~peer_sec (s : peer_sender) payload =
  Mutex.lock s.mu;
  let need_reset = s.reset_conn in
  if need_reset then s.reset_conn <- false;
  Mutex.unlock s.mu;
  if need_reset then drop_sender_fd s;
  let try_write ch =
    if fd_is_closed (Raft_peer_sec.fd ch) then (drop_sender_fd s; false)
    else try Raft_peer_sec.write_frame ch ~tag:tag_raft_msg payload; true with _ -> drop_sender_fd s; false
  in
  match s.ch with
  | Some ch when try_write ch -> ()
  | _ -> (
      match connect_channel ~peer_sec ~timeout_s:(if peer_sec <> None then 1.5 else 0.35) s.peer with
      | Error _ -> ()
      | Ok (ch, ip) ->
          s.ch <- Some ch;
          Mutex.lock s.mu; s.connected_ip <- Some ip; Mutex.unlock s.mu;
          ignore (try_write ch))

let sender_loop ~peer_sec stop_flag get_faults s =
  Fun.protect ~finally:(fun () -> drop_sender_fd s) (fun () ->
    try
      while (not !stop_flag) && not s.removed do
        Mutex.lock s.mu;
        while Queue.is_empty s.queue && (not !stop_flag) && not s.removed do
          Condition.wait s.cond s.mu
        done;
        let batch = ref [] in
        while not (Queue.is_empty s.queue) do batch := Queue.pop s.queue :: !batch done;
        Mutex.unlock s.mu;
        List.iter
          (fun payload ->
            if (not !stop_flag) && not s.removed then (
              let f = get_faults () in
              if not (List.mem s.peer.id f.blocked_peers) then (
                if f.delay_ms > 0 then Thread.delay (float_of_int f.delay_ms /. 1000.0);
                if (not !stop_flag) && not s.removed then send_raw_to_peer ~peer_sec s payload)))
          (List.rev !batch)
      done
    with Unix.Unix_error _ | Failure _ -> ())

let handle_inbound ~peer_sec stop_flag get_faults on_peer_ip handlers fd peer_addr =
  let remote_ip = match peer_addr with Unix.ADDR_INET (ip, _) -> Some ip | _ -> None in
  Fun.protect ~finally:(fun () -> close_quiet fd) (fun () ->
      try
        (try
           Unix.setsockopt fd Unix.TCP_NODELAY true;
           Unix.setsockopt_float fd Unix.SO_RCVTIMEO 2.0;
           Unix.setsockopt_float fd Unix.SO_SNDTIMEO 2.0
         with Unix.Unix_error _ -> ());
        let ch_opt =
          match peer_sec with
          | None -> Some (Raft_peer_sec.wrap_plain fd)
          | Some cfg -> (match Raft_peer_sec.handshake_server cfg fd with Ok ch -> Some ch | Error _ -> None)
        in
        match ch_opt with
        | None -> ()
        | Some ch ->
        let auth_id = Raft_peer_sec.peer_node_id ch in
        let reply tag resp = try Raft_peer_sec.write_frame ch ~tag (encode_result_bytes resp) with _ -> () in
        let rec loop () =
          if not (wait_readable ~stop_flag fd) then ()
          else
            match Raft_peer_sec.read_frame ch with
            | Error _ -> ()
            | Ok (tag, payload) when tag = tag_raft_msg ->
                (match Raft_core_wire.decode_message payload with
                | Ok m when (not (List.mem m.from_node (get_faults ()).blocked_peers))
                         && (match auth_id with None -> true | Some id -> id = m.from_node) ->
                    Option.iter (on_peer_ip m.from_node) remote_ip;
                    handlers.on_message m
                | _ -> ());
                loop ()
            | Ok (tag, payload) when tag = tag_snap_manifest_req ->
                reply tag_snap_manifest_resp (Result.map Raft_snapshot.encode_manifest (handlers.on_manifest_req ~digest:payload))
            | Ok (tag, payload) when tag = tag_snap_chunk_req ->
                let resp = Result.bind (decode_chunk_req payload) (fun (segment, offset, length) -> handlers.on_chunk_req ~segment ~offset ~length) in
                reply tag_snap_chunk_resp resp
            | Ok (tag, payload) when tag = tag_forward_append_req ->
                let resp = Result.map (fun (atomic, xs) -> encode_outcomes (handlers.on_forward_append ~atomic xs)) (Raft_command.decode_batch_full payload) in
                reply tag_forward_append_resp resp
            | Ok _ -> ()
        in
        loop ()
      with Unix.Unix_error _ | Failure _ -> ())

let max_inbound_conns = 64

let accept_loop ~peer_sec stop_flag get_faults on_peer_ip listen_fd handlers =
  let in_mu = Mutex.create () and active = ref 0 in
  while not !stop_flag do
    match Unix.select [ listen_fd ] [] [] 0.1 with
    | [], _, _ -> ()
    | _ :: _, _, _ -> (
        match Unix.accept listen_fd with
        | fd, addr ->
            Mutex.lock in_mu;
            let ok = if !active < max_inbound_conns then (incr active; true) else false in
            Mutex.unlock in_mu;
            if not ok then close_quiet fd
            else ignore (Thread.create (fun () ->
                Fun.protect ~finally:(fun () -> Mutex.lock in_mu; decr active; Mutex.unlock in_mu)
                  (fun () -> handle_inbound ~peer_sec stop_flag get_faults on_peer_ip handlers fd addr)) ())
        | exception Unix.Unix_error _ -> ())
    | exception Unix.Unix_error _ -> ()
  done

let get_faults t = Mutex.lock t.mu; let f = t.faults in Mutex.unlock t.mu; f
let set_faults t cfg = Mutex.lock t.mu; t.faults <- cfg; Mutex.unlock t.mu

let add_peer_locked t p =
  Hashtbl.replace t.peers p.id p;
  if p.id <> t.self_id then
    match Hashtbl.find_opt t.senders p.id with
    | Some s ->
        if s.peer.host <> p.host || s.peer.port <> p.port then (
          Mutex.lock s.mu; s.peer <- p; s.reset_conn <- true; Mutex.unlock s.mu)
    | None ->
        let s = { peer = p; mu = Mutex.create (); cond = Condition.create ();
                  queue = Queue.create (); ch = None; connected_ip = None; reset_conn = false; removed = false } in
        Hashtbl.replace t.senders p.id s;
        ignore (Thread.create (fun () -> sender_loop ~peer_sec:t.peer_sec t.stop_flag (fun () -> get_faults t) s) ())

let notify_peer_ip t id ip =
  Mutex.lock t.mu; let sender_opt = Hashtbl.find_opt t.senders id in Mutex.unlock t.mu;
  Option.iter (fun (s : peer_sender) -> Mutex.lock s.mu; if s.connected_ip <> Some ip then s.reset_conn <- true; Mutex.unlock s.mu) sender_opt

let add_peer t p = Mutex.lock t.mu; Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) (fun () -> add_peer_locked t p)

let remove_peer t id =
  Mutex.lock t.mu; Hashtbl.remove t.peers id;
  let sender_opt = Hashtbl.find_opt t.senders id in Hashtbl.remove t.senders id;
  Mutex.unlock t.mu;
  Option.iter (fun (s : peer_sender) -> Mutex.lock s.mu; s.removed <- true; Condition.broadcast s.cond; Mutex.unlock s.mu) sender_opt

let start ~self_id ~host ~port ~peers ?peer_sec ~handlers () =
  try
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
    Unix.listen fd 128;
    let bound_port = match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> port in
    let t =
      { self_id; listen_fd = fd; bound_port; peer_sec; mu = Mutex.create ();
        peers = Hashtbl.create 16; senders = Hashtbl.create 16;
        faults = default_faults; rng = Random.State.make_self_init (); stop_flag = ref false }
    in
    List.iter (add_peer t) peers;
    ignore (Thread.create (fun () -> accept_loop ~peer_sec t.stop_flag (fun () -> get_faults t) (notify_peer_ip t) fd handlers) ());
    Ok t
  with Failure msg -> Error msg | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let bound_port t = t.bound_port

let list_peers t =
  Mutex.lock t.mu;
  let ps = Hashtbl.fold (fun _ p acc -> p :: acc) t.peers [] in
  Mutex.unlock t.mu;
  List.sort (fun (a : peer) (b : peer) -> Int64.compare a.id b.id) ps

let send_message t (m : Raft_core.message) =
  Mutex.lock t.mu;
  let f = t.faults in
  let blocked = List.mem m.to_node f.blocked_peers in
  let drop = blocked || (f.drop_pct > 0 && Random.State.int t.rng 100 < f.drop_pct) in
  let dup = (not drop) && f.dup_pct > 0 && Random.State.int t.rng 100 < f.dup_pct in
  let sender_opt = if drop then None else Hashtbl.find_opt t.senders m.to_node in
  Mutex.unlock t.mu;
  match sender_opt with
  | None -> ()
  | Some s ->
      let raw = Raft_core_wire.encode_message m in
      Mutex.lock s.mu;
      if Queue.length s.queue < 512 then Queue.push raw s.queue;
      if dup && Queue.length s.queue < 512 then Queue.push raw s.queue;
      Condition.signal s.cond;
      Mutex.unlock s.mu

let rpc_call t ~peer_id ~timeout_s ~req_tag ~resp_tag payload =
  Mutex.lock t.mu;
  let blocked = List.mem peer_id t.faults.blocked_peers in
  let peer_opt = if blocked then None else Hashtbl.find_opt t.peers peer_id in
  Mutex.unlock t.mu;
  if blocked then Error "peer blocked by fault injection"
  else
    match peer_opt with
    | None -> Error "unknown peer"
    | Some p -> (
        match connect_channel ~peer_sec:t.peer_sec ~timeout_s p with
        | Error e -> Error e
        | Ok (ch, _) ->
            Fun.protect ~finally:(fun () -> close_quiet (Raft_peer_sec.fd ch)) (fun () ->
                try
                  Raft_peer_sec.write_frame ch ~tag:req_tag payload;
                  match Raft_peer_sec.read_frame ch with
                  | Ok (tag, body) when tag = resp_tag -> decode_result_bytes body
                  | Ok _ -> Error "unexpected response tag"
                  | Error e -> Error e
                with exn -> Error (Printexc.to_string exn)))

let fetch_manifest t ~peer_id ~digest =
  Result.bind
    (rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_snap_manifest_req ~resp_tag:tag_snap_manifest_resp digest)
    Raft_snapshot.decode_manifest

let fetch_chunk t ~peer_id ~segment ~offset ~length =
  rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_snap_chunk_req ~resp_tag:tag_snap_chunk_resp
    (encode_chunk_req ~segment ~offset ~length)

let forward_append t ?atomic ~peer_id inputs =
  Result.bind (Raft_command.encode_batch ?atomic inputs) (fun raw ->
      Result.bind
        (rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_forward_append_req ~resp_tag:tag_forward_append_resp raw)
        decode_outcomes)

let stop t =
  t.stop_flag := true;
  close_quiet t.listen_fd;
  Mutex.lock t.mu;
  let senders = Hashtbl.fold (fun _ s acc -> s :: acc) t.senders [] in
  Mutex.unlock t.mu;
  List.iter (fun (s : peer_sender) -> Mutex.lock s.mu; Condition.broadcast s.cond; Mutex.unlock s.mu) senders
