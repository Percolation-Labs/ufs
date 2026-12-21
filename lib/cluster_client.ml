open Net_peer

let ( let* ) = Result.bind

type t = {
  journal : Disk_store.t;
  dir : string;
  mutable authority : Cluster_authority.state;
  mutable poisoned : bool;
}

let store t = t.journal
let close t = Disk_store.close t.journal
let config t = t.authority.Cluster_authority.config

let input (f : Frame.t) : Disk_store.append_input =
  {
    request_id = f.request_id;
    commit_ts_ms = f.commit_ts_ms;
    valid_from_ms = f.valid_from_ms;
    valid_to_ms = f.valid_to_ms;
    entity_type = f.entity_type;
    key = f.key;
    kind = f.kind;
    schema = f.schema;
    author = f.author;
    basis = f.basis;
    refs = f.refs;
    payload = f.payload;
  }

let digest (i : Disk_store.append_input) =
  Frame.payload_digest ~valid_from_ms:i.valid_from_ms ~valid_to_ms:i.valid_to_ms
    ~entity_type:i.entity_type ~key:i.key ~kind:i.kind ~schema:i.schema ~author:i.author
    ~basis:i.basis ~refs:i.refs ~payload:i.payload

let save t pending =
  let next = { t.authority with Cluster_authority.pending } in
  match Cluster_authority.save ~dir:t.dir next with
  | Ok () ->
      t.authority <- next;
      Ok ()
  | Error e ->
      t.poisoned <- true;
      Error e

let frame t (i : Disk_store.append_input) =
  let st = Disk_store.stats t.journal in
  let prior =
    Disk_store.get_key t.journal ~entity_type:i.entity_type ~key:i.key
  in
  Frame.make ~lineage:st.lineage ~stream:st.stream ~epoch:(config t).epoch
    ~lsn:(Int64.succ st.committed_lsn)
    ~request_id:i.request_id
    ~prev_key_lsn:(Option.map (fun (f : Frame.t) -> f.lsn) prior)
    ~rev:
      (Option.fold ~none:1L ~some:(fun (f : Frame.t) -> Int64.succ f.rev) prior)
    ~commit_ts_ms:i.commit_ts_ms ~valid_from_ms:i.valid_from_ms
    ?valid_to_ms:i.valid_to_ms ~entity_type:i.entity_type ~key:i.key
    ~kind:i.kind ~schema:i.schema ~author:i.author ~basis:i.basis ~refs:i.refs
    ~prev_frame_crc:0l i.payload

let rpc = function
  | Error (Fenced _) -> Error "peer fenced coordinator"
  | result -> Result.map_error string_of_peer_error result

let synchronize t (p : peer_addr) =
  let cfg = config t and frames = Disk_store.committed_frames t.journal in
  let st = Disk_store.stats t.journal in
  let* pong = rpc (Client.ping ~host:p.host ~port:p.port ()) in
  if pong.peer_id <> p.peer_id then Error "peer identity mismatch"
  else if pong.fenced_epoch >= cfg.epoch || pong.epoch > cfg.epoch then
    Error "peer fenced coordinator"
  else if pong.durable_lsn > st.committed_lsn then
    Error "peer has unresolved tail"
  else
    let rec send = function
      | [] -> Ok ()
      | (f : Frame.t) :: rest ->
          let* ack =
            rpc
              (Client.append ~host:p.host ~port:p.port ~epoch:cfg.epoch ~lac:0L
                 f)
          in
          if ack.lsn <> f.lsn || ack.rev <> f.rev || ack.epoch <> cfg.epoch then
            Error "repair acknowledgement mismatch"
          else send rest
    in
    let* () = send frames in
    let* seal =
      rpc
        (Client.seal ~host:p.host ~port:p.port ~epoch:cfg.epoch
           ~committed_lsn:st.committed_lsn ())
    in
    if
      seal.epoch <> cfg.epoch
      || seal.sealed_up_to_lsn <> st.committed_lsn
      || seal.digest_hex <> compute_prefix_digest frames
    then Error "sealed prefix mismatch"
    else Ok ()

let repair t =
  let cfg = config t in
  let results = List.map (fun p -> synchronize t p) cfg.peers in
  let count = List.length (List.filter Result.is_ok results) in
  if
    List.exists
      (function Error "peer fenced coordinator" -> true | _ -> false)
      results
  then Error "peer fenced coordinator"
  else if count >= cfg.qa then Ok ()
  else Error (Printf.sprintf "repair quorum unavailable: %d/%d" count cfg.qa)

let verify t =
  let* own = Disk_store.verify_disk t.journal in
  let cfg = config t and st = Disk_store.stats t.journal in
  let expected =
    compute_prefix_digest (Disk_store.committed_frames t.journal)
  in
  let matches (p : peer_addr) =
    let identity = Client.ping ~host:p.host ~port:p.port () in
    match identity with
    | Error _ -> false
    | Ok pong
      when pong.peer_id <> p.peer_id
           || pong.fenced_epoch >= cfg.epoch
           || pong.epoch > cfg.epoch ->
        false
    | Ok _ -> (
        match
          Client.fetch_committed ~host:p.host ~port:p.port
            ~up_to_lsn:st.committed_lsn ()
        with
        | Ok r -> r.up_to_lsn = st.committed_lsn && r.digest_hex = expected
        | Error _ -> false)
  in
  if List.length (List.filter matches cfg.peers) >= cfg.qa then Ok own
  else Error "committed prefix lacks matching peer quorum"

let settle t (f : Frame.t) =
  let cfg = config t in
  let* _ =
    Client.quorum_append ~peers:cfg.peers ~qa:cfg.qa ~epoch:cfg.epoch
      ~lac:(Int64.pred f.lsn) f
    |> Result.map_error (fun (e, _) -> string_of_peer_error e)
  in
  match Disk_store.append t.journal (input f) with
  | Disk_store.Rejected e -> Error e
  | Disk_store.Unresolved u -> Error u.reason
  | Disk_store.Committed receipt ->
      let* () = repair t in
      let* () = save t None in
      Ok { receipt with Disk_store.epoch = cfg.epoch }

let append t (i : Disk_store.append_input) =
  let unresolved reason =
    Disk_store.Unresolved { request_id = i.request_id; reason }
  in
  if t.poisoned then
    unresolved "coordinator metadata persistence failed; reopen required"
  else if i.request_id = "" then
    Disk_store.Rejected "cluster writes require request_id"
  else
    match t.authority.pending with
    | Some f when f.request_id <> i.request_id || digest (input f) <> digest i
      ->
        unresolved "pending request must be reconciled before another write"
    | pending -> (
        let existing =
          Disk_store.committed_frames t.journal
          |> List.find_opt (fun (f : Frame.t) -> f.request_id = i.request_id)
        in
        match (existing, pending) with
        | Some f, _ when digest (input f) <> digest i ->
            Disk_store.Rejected "request_id payload conflict"
        | Some _, None -> (
            match Disk_store.append t.journal i with
            | Disk_store.Committed r ->
                Disk_store.Committed { r with epoch = (config t).epoch }
            | other -> other)
        | _ -> (
            let f = Option.value ~default:(frame t i) pending in
            match
              let* () = save t (Some f) in
              settle t f
            with
            | Ok r -> Disk_store.Committed r
            | Error e -> unresolved e))

let open_client ~dir ~stream ~peers ~qa ~epoch () =
  let peers =
    List.sort
      (fun (a : peer_addr) (b : peer_addr) ->
        String.compare a.peer_id b.peer_id)
      peers
  in
  let unique key =
    List.length (List.sort_uniq compare (List.map key peers))
    = List.length peers
  in
  if
    epoch <= 0L
    || qa <= List.length peers / 2
    || qa > List.length peers
    || (not (unique (fun (p : peer_addr) -> p.peer_id)))
    || not (unique (fun (p : peer_addr) -> (p.host, p.port)))
  then Error "invalid fixed majority ensemble"
  else
    let* journal = Disk_store.open_store ~dir ~stream () in
    let cfg : Cluster_authority.config =
      { stream; epoch; qa; peers; lineage = (Disk_store.stats journal).lineage }
    in
    let opened =
      let* saved = Cluster_authority.load ~dir in
      let* authority =
        match saved with
        | Some s when s.config <> cfg ->
            Error "coordinator ensemble/epoch/lineage mismatch"
        | Some s -> Ok s
        | None when (Disk_store.stats journal).committed_lsn <> 0L ->
            Error
              "nonempty journal has no coordinator authority; explicit \
               recovery required"
        | None ->
            let s : Cluster_authority.state =
              { config = cfg; pending = None }
            in
            let* () = Cluster_authority.save ~dir s in
            Ok s
      in
      let t = { journal; dir; authority; poisoned = false } in
      let* () =
        match authority.pending with
        | None -> repair t
        | Some f -> Result.map (fun _ -> ()) (settle t f)
      in
      Ok t
    in
    match opened with
    | Ok _ as r -> r
    | Error _ as e ->
        Disk_store.close journal;
        e
