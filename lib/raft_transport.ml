(* Dedicated framed CRC32C TCP peer transport with per-peer sender threads. *)

open Raft_transport_wire

type peer = { id : Raft_core.node_id; host : string; port : int }

type handlers = {
  on_message : Raft_core.message -> unit;
  on_manifest_req : unit -> (Raft_snapshot.manifest, string) result;
  on_chunk_req : segment:int -> offset:int -> length:int -> (string, string) result;
  on_forward_append : Disk_store.append_input list -> Disk_store.append_outcome list;
}

type peer_sender = {
  peer : peer;
  mu : Mutex.t;
  cond : Condition.t;
  queue : string Queue.t;
  mutable fd : Unix.file_descr option;
}

type t = {
  listen_fd : Unix.file_descr;
  bound_port : int;
  peers : (Raft_core.node_id, peer) Hashtbl.t;
  senders : (Raft_core.node_id, peer_sender) Hashtbl.t;
  stop_flag : bool ref;
}

let close_quiet fd = try Unix.close fd with Unix.Unix_error _ -> ()

let connect_peer ~timeout_s (p : peer) =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  try
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout_s;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout_s;
    let addr =
      try Unix.inet_addr_of_string p.host
      with Failure _ -> (Unix.gethostbyname p.host).Unix.h_addr_list.(0)
    in
    Unix.connect fd (Unix.ADDR_INET (addr, p.port));
    Ok fd
  with exn ->
    close_quiet fd;
    Error (Printexc.to_string exn)

let drop_sender_fd s =
  match s.fd with
  | None -> ()
  | Some fd ->
      close_quiet fd;
      s.fd <- None

let send_raw_to_peer s payload =
  let try_write fd =
    try
      write_frame fd ~tag:tag_raft_msg payload;
      true
    with _ ->
      drop_sender_fd s;
      false
  in
  match s.fd with
  | Some fd when try_write fd -> ()
  | _ -> (
      match connect_peer ~timeout_s:0.35 s.peer with
      | Error _ -> ()
      | Ok fd ->
          s.fd <- Some fd;
          ignore (try_write fd))

let sender_loop stop_flag s =
  while not !stop_flag do
    Mutex.lock s.mu;
    while Queue.is_empty s.queue && not !stop_flag do
      Condition.wait s.cond s.mu
    done;
    let batch = ref [] in
    while not (Queue.is_empty s.queue) do
      batch := Queue.pop s.queue :: !batch
    done;
    Mutex.unlock s.mu;
    List.iter (fun payload -> if not !stop_flag then send_raw_to_peer s payload) (List.rev !batch)
  done;
  drop_sender_fd s

let handle_inbound handlers fd =
  Fun.protect
    ~finally:(fun () -> close_quiet fd)
    (fun () ->
      (try
         Unix.setsockopt fd Unix.TCP_NODELAY true;
         Unix.setsockopt_float fd Unix.SO_RCVTIMEO 1.0;
         Unix.setsockopt_float fd Unix.SO_SNDTIMEO 2.0
       with Unix.Unix_error _ -> ());
      let rec loop () =
        match read_frame fd with
        | Error _ -> ()
        | Ok (tag, payload) when tag = tag_raft_msg ->
            (match Raft_core_wire.decode_message payload with
            | Ok m -> handlers.on_message m
            | Error _ -> ());
            loop ()
        | Ok (tag, _) when tag = tag_snap_manifest_req ->
            let resp =
              match handlers.on_manifest_req () with
              | Ok m -> Ok (Raft_snapshot.encode_manifest m)
              | Error e -> Error e
            in
            (try write_frame fd ~tag:tag_snap_manifest_resp (encode_result_bytes resp) with _ -> ())
        | Ok (tag, payload) when tag = tag_snap_chunk_req ->
            let resp =
              match decode_chunk_req payload with
              | Error e -> Error e
              | Ok (segment, offset, length) -> handlers.on_chunk_req ~segment ~offset ~length
            in
            (try write_frame fd ~tag:tag_snap_chunk_resp (encode_result_bytes resp) with _ -> ())
        | Ok (tag, payload) when tag = tag_forward_append_req ->
            let resp =
              match Raft_command.decode_batch payload with
              | Error e -> Error e
              | Ok inputs -> Ok (encode_outcomes (handlers.on_forward_append inputs))
            in
            (try write_frame fd ~tag:tag_forward_append_resp (encode_result_bytes resp) with _ -> ())
        | Ok _ -> ()
      in
      loop ())

let accept_loop stop_flag listen_fd handlers =
  while not !stop_flag do
    match Unix.select [ listen_fd ] [] [] 0.1 with
    | [], _, _ -> ()
    | _ :: _, _, _ -> (
        match Unix.accept listen_fd with
        | fd, _ -> ignore (Thread.create (fun () -> handle_inbound handlers fd) ())
        | exception Unix.Unix_error _ -> ())
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
    | exception Unix.Unix_error _ -> ()
  done

let start ~self_id ~host ~port ~peers ~handlers =
  try
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    let addr = Unix.inet_addr_of_string host in
    Unix.bind fd (Unix.ADDR_INET (addr, port));
    Unix.listen fd 128;
    let bound_port =
      match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> port
    in
    let peer_tbl = Hashtbl.create 16 and sender_tbl = Hashtbl.create 16 in
    let stop_flag = ref false in
    List.iter
      (fun p ->
        Hashtbl.replace peer_tbl p.id p;
        if p.id <> self_id then (
          let s = { peer = p; mu = Mutex.create (); cond = Condition.create (); queue = Queue.create (); fd = None } in
          Hashtbl.replace sender_tbl p.id s;
          ignore (Thread.create (fun () -> sender_loop stop_flag s) ())))
      peers;
    ignore (Thread.create (fun () -> accept_loop stop_flag fd handlers) ());
    Ok { listen_fd = fd; bound_port; peers = peer_tbl; senders = sender_tbl; stop_flag }
  with
  | Failure msg -> Error msg
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let bound_port t = t.bound_port

let send_message t (m : Raft_core.message) =
  match Hashtbl.find_opt t.senders m.to_node with
  | None -> ()
  | Some s ->
      let raw = Raft_core_wire.encode_message m in
      Mutex.lock s.mu;
      if Queue.length s.queue < 512 then Queue.push raw s.queue;
      Condition.signal s.cond;
      Mutex.unlock s.mu

let rpc_call t ~peer_id ~timeout_s ~req_tag ~resp_tag payload =
  match Hashtbl.find_opt t.peers peer_id with
  | None -> Error "unknown peer"
  | Some p -> (
      match connect_peer ~timeout_s p with
      | Error e -> Error e
      | Ok fd ->
          Fun.protect
            ~finally:(fun () -> close_quiet fd)
            (fun () ->
              try
                write_frame fd ~tag:req_tag payload;
                match read_frame fd with
                | Ok (tag, body) when tag = resp_tag -> decode_result_bytes body
                | Ok _ -> Error "unexpected response tag"
                | Error e -> Error e
              with exn -> Error (Printexc.to_string exn)))

let fetch_manifest t ~peer_id =
  match rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_snap_manifest_req ~resp_tag:tag_snap_manifest_resp "" with
  | Error e -> Error e
  | Ok bytes -> Raft_snapshot.decode_manifest bytes

let fetch_chunk t ~peer_id ~segment ~offset ~length =
  let req = encode_chunk_req ~segment ~offset ~length in
  rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_snap_chunk_req ~resp_tag:tag_snap_chunk_resp req

let forward_append t ~peer_id inputs =
  match Raft_command.encode_batch inputs with
  | Error e -> Error e
  | Ok raw -> (
      match rpc_call t ~peer_id ~timeout_s:3.0 ~req_tag:tag_forward_append_req ~resp_tag:tag_forward_append_resp raw with
      | Error e -> Error e
      | Ok body -> decode_outcomes body)

let stop t =
  t.stop_flag := true;
  close_quiet t.listen_fd;
  Hashtbl.iter
    (fun _ s ->
      Mutex.lock s.mu;
      Condition.broadcast s.cond;
      Mutex.unlock s.mu)
    t.senders
