open Recollect

let fail message =
  Printf.eprintf "recollectd: %s\n%!" message;
  exit 1

let parse_peer_triple text =
  try
    let at = String.index text '@' in
    let colon = String.rindex text ':' in
    let peer_id = String.sub text 0 at in
    let host = String.sub text (at + 1) (colon - at - 1) in
    let port = int_of_string (String.sub text (colon + 1) (String.length text - colon - 1)) in
    if peer_id = "" || host = "" || port < 1 || port > 65535 then raise Exit;
    (peer_id, host, port)
  with Not_found | Invalid_argument _ | Failure _ | Exit ->
    raise (Arg.Bad "peer expects id@host:port,id@host:port,...")

let raft_peer text : Raft_transport.peer =
  let id_s, host, port = parse_peer_triple text in
  let id =
    try Int64.of_string id_s
    with Failure _ -> raise (Arg.Bad "--raft-peers requires positive integer node IDs")
  in
  if id <= 0L then raise (Arg.Bad "--raft-peers requires positive integer node IDs");
  { id; host; port }

let parse_raft_id raw =
  if String.lowercase_ascii (String.trim raw) = "auto" then
    match Sys.getenv_opt "HOSTNAME" with
    | None | Some "" ->
        raise (Arg.Bad "--raft-id auto requires HOSTNAME environment variable with trailing -<ordinal>")
    | Some host -> (
        match String.rindex_opt host '-' with
        | None ->
            raise
              (Arg.Bad
                 (Printf.sprintf "--raft-id auto: HOSTNAME '%s' has no trailing -<ordinal>" host))
        | Some dash ->
            let suffix = String.sub host (dash + 1) (String.length host - dash - 1) in
            (match Int64.of_string_opt suffix with
            | Some n when n >= 0L -> Int64.succ n
            | _ ->
                raise
                  (Arg.Bad
                     (Printf.sprintf
                        "--raft-id auto: HOSTNAME '%s' has invalid trailing ordinal '%s'" host suffix))))
  else
    match Int64.of_string_opt raw with
    | Some id when id > 0L -> id
    | _ -> raise (Arg.Bad "--raft-id requires a positive integer or 'auto'")

let serve ~host ~port ~admin_host ~admin_port ~auth ~max_connections ~incremental_index
    ~ivf_nlist ~ivf_nprobe ~dir ~endpoint_file ~lifeline ~idle_shutdown_ms ~on_drain store backend close =
  let stop = ref false in
  let sig_received = Atomic.make false in
  let endpoint_cleanup = ref (fun () -> ()) in
  let ll =
    Option.map
      (fun path ->
        try Lifeline.start ~path ~idle_shutdown_ms ~on_idle:(fun () -> Atomic.set sig_received true) ()
        with
        | Failure msg -> fail msg
        | Unix.Unix_error (e, fn, _) -> fail (fn ^ ": " ^ Unix.error_message e))
      lifeline
  in
  List.iter
    (fun signal -> Sys.set_signal signal (Sys.Signal_handle (fun _ -> Atomic.set sig_received true)))
    [ Sys.sigint; Sys.sigterm ];
  let sig_thread =
    Thread.create
      (fun () ->
        let rec watch () =
          if !stop then ()
          else if Atomic.get sig_received then (
            (try on_drain () with _ -> ());
            stop := true)
          else (Thread.delay 0.02; watch ())
        in
        watch ())
      ()
  in
  let on_ready bound_port =
    let st = Disk_store.stats store in
    Option.iter
      (fun path ->
        endpoint_cleanup :=
          Lifeline.write_endpoint ~path ~host ~port:bound_port ~stream:st.stream ~lineage:st.lineage ())
      endpoint_file;
    Printf.printf
      "recollectd listening on http://%s:%d dir=%s stream=%s lineage=%s committed_lsn=%Ld records=%d\n%!"
      host bound_port dir st.stream st.lineage st.committed_lsn st.record_count
  in
  let surface, admin_thread =
    match admin_port with
    | None -> (Grant_auth.All, None)
    | Some ap ->
        let on_admin_ready bp = Printf.printf "recollectd admin listening on http://%s:%d\n%!" admin_host bp in
        let th =
          Thread.create
            (fun () ->
              Http_server.serve ~host:admin_host ~stop ~on_ready:on_admin_ready ?backend ~auth
                ~surface:Grant_auth.Admin ~max_connections ~incremental_index ?ivf_nlist ?ivf_nprobe
                ~port:ap store)
            ()
        in
        (Grant_auth.Data, Some th)
  in
  Fun.protect
    ~finally:(fun () ->
      stop := true;
      (try Thread.join sig_thread with _ -> ());
      Option.iter (fun th -> try Thread.join th with _ -> ()) admin_thread;
      Option.iter Lifeline.stop ll;
      !endpoint_cleanup ();
      close ())
    (fun () ->
      Http_server.serve ~host ~stop ~on_ready ?backend ~auth ~surface ~max_connections
        ~incremental_index ?ivf_nlist ?ivf_nprobe ~port store)

let build_auth ~mode ~secret ~jwks_url ~revocation_url ~issuer ~audience ~stream_grant ~bind_author =
  match String.lowercase_ascii (String.trim mode) with
  | "off" | "" -> Grant_auth.off
  | "dev-hs256" | "hs256" ->
      let sec = match secret with Some s when s <> "" -> s | _ -> (match Sys.getenv_opt "UF_SECRET" with Some s when s <> "" -> s | _ -> fail "--auth-mode dev-hs256 requires --auth-secret or UF_SECRET (>= 32 bytes)") in
      (match Grant_auth.hs256_config ~secret:sec ~issuer ~audience ?stream_grant ~bind_author () with Ok cfg -> cfg | Error e -> fail e)
  | "oidc-jwks" | "rs256" | "jwks" ->
      let jwks_source = match jwks_url with Some s when String.trim s <> "" -> Grant_jwks.source_of_string s | _ -> fail "--auth-mode oidc-jwks requires --auth-jwks-url" in
      let revocation_source = Option.map Grant_jwks.source_of_string (match revocation_url with Some s when String.trim s <> "" -> Some s | _ -> None) in
      (match Grant_auth.oidc_jwks_config ~jwks_source ?revocation_source ~issuer ~audience ?stream_grant ~bind_author () with Ok cfg -> cfg | Error e -> fail e)
  | other -> fail ("unsupported --auth-mode (use off, dev-hs256, or oidc-jwks): " ^ other)

let build_peer_sec ~ca ~cert ~key ~lineage ~node_id =
  match (ca, cert, key) with
  | None, None, None -> None
  | Some ca_path, Some cert_path, Some key_path -> (
      match Raft_peer_sec.load_config ~ca_path ~cert_path ~key_path ~lineage ~self_id:node_id with
      | Ok cfg -> Some cfg | Error e -> fail ("raft peer mTLS config error: " ^ e))
  | _ -> fail "--raft-tls-ca, --raft-tls-cert, and --raft-tls-key must all be supplied together"

let with_lock mu f = Mutex.lock mu; Fun.protect ~finally:(fun () -> Mutex.unlock mu) f

let locked_local_backend mu store : Http_types.backend =
  {
    append = (fun inp -> with_lock mu (fun () -> Disk_store.append store inp));
    append_batch = (fun ?atomic inps -> with_lock mu (fun () -> Disk_store.append_batch store ?atomic inps));
    verify = (fun () -> with_lock mu (fun () -> Disk_store.verify_disk store));
    read_barrier = (fun () -> Ok ());
    require_request_id = false;
    with_store = (fun f -> with_lock mu (fun () -> f store));
    raft_admin = (fun _ -> None);
  }

let start ~dir ~host ~port ~admin_host ~admin_port ~auth ~max_connections ~drain_ms
    ~endpoint_file ~lifeline ~idle_shutdown_ms ~checkpoint_every ~keep_checkpoints
    ~stream ~max_bytes ~max_segment_bytes ~max_retry_entries ~max_hot_segments
    ~incremental_index ~ivf_nlist ~ivf_nprobe
    ~raft_id ~raft_port ~raft_peers ~raft_lineage ~raft_compact_after ~raft_fault_api
    ~raft_tick_ms ~raft_election_ticks ~raft_heartbeat_ticks
    ~raft_write_timeout_ms ~raft_read_timeout_ms ~raft_tls_ca ~raft_tls_cert ~raft_tls_key
    ~otel_endpoint ~otel_interval_ms =
  match raft_id with
  | Some node_id -> (
      if raft_peers = [] then fail "--raft-id requires --raft-peers";
      let lineage = match raft_lineage with Some l when String.trim l <> "" -> l | _ -> fail "--raft-id requires --raft-lineage" in
      let peer_sec = build_peer_sec ~ca:raft_tls_ca ~cert:raft_tls_cert ~key:raft_tls_key ~lineage ~node_id in
      match
        Raft_node.start ~node_id ~lineage ~stream:(Option.value stream ~default:"uf.events") ~dir ~host ~raft_port ~peers:raft_peers
          ?max_bytes ?max_segment_bytes ?max_retry_entries ?max_hot_segments
          ?compact_after:raft_compact_after ~fault_api_enabled:raft_fault_api
          ?tick_ms:raft_tick_ms ?election_ticks:raft_election_ticks
          ?heartbeat_ticks:raft_heartbeat_ticks ?peer_sec
          ?write_timeout_ms:raft_write_timeout_ms ?read_timeout_ms:raft_read_timeout_ms
          ?otel_endpoint ~otel_interval_ms ()
      with
      | Error e -> fail e
      | Ok node ->
          let ckpt_auto =
            Checkpoint_auto.start ~dir ~every_lsn:(Int64.of_int checkpoint_every)
              ~keep:keep_checkpoints ~with_store:(fun f -> Raft_node.with_store node f) ()
          in
          let on_drain () =
            match Raft_node.drain ~timeout_ms:(max 0 drain_ms) node with
            | Ok _ -> ()
            | Error e -> Printf.eprintf "recollectd: graceful drain warning: %s\n%!" e
          in
          serve ~host ~port ~admin_host ~admin_port ~auth ~max_connections ~incremental_index
            ~ivf_nlist ~ivf_nprobe ~dir ~endpoint_file ~lifeline ~idle_shutdown_ms ~on_drain
            (Raft_node.store node) (Some (Raft_node.backend node))
            (fun () -> Checkpoint_auto.stop ckpt_auto; Raft_node.stop node))
  | None -> (
      match Disk_store.open_store ~dir ?max_bytes ?max_segment_bytes ?max_retry_entries ?max_hot_segments ?stream:(match stream with Some _ -> stream | None when Sys.file_exists (Filename.concat dir "meta.rcl") -> None | None -> Some "uf.events") () with
      | Error e -> fail e
      | Ok store ->
          let store_mu = Mutex.create () in
          let with_store f = with_lock store_mu (fun () -> f store) in
          let backend = Some (locked_local_backend store_mu store) in
          let ckpt_auto =
            Checkpoint_auto.start ~dir ~every_lsn:(Int64.of_int checkpoint_every)
              ~keep:keep_checkpoints ~with_store ()
          in
          let exp =
            match otel_endpoint with
            | Some ep when String.trim ep <> "" ->
                let tr = Otel.create_tracer ~scope:"recollect.store" ~resource_attrs:(Http_raft_otel.single_resource_attrs (Disk_store.stats store)) () in
                (match Otel.start_exporter ~endpoint:ep ~interval_ms:otel_interval_ms ~tracer:tr
                         ~metrics_fn:(fun () -> with_store Http_raft_otel.single_node_metrics_json) with
                | Ok e -> Some e | Error msg -> Checkpoint_auto.stop ckpt_auto; fail msg)
            | _ -> None
          in
          serve ~host ~port ~admin_host ~admin_port ~auth ~max_connections ~incremental_index
            ~ivf_nlist ~ivf_nprobe ~dir ~endpoint_file ~lifeline ~idle_shutdown_ms ~on_drain:ignore store backend
            (fun () -> Checkpoint_auto.stop ckpt_auto; Option.iter Otel.stop_exporter exp; Disk_store.close store))

let () =
  let dir = ref "./recollect-data" and host = ref "127.0.0.1" in
  let port = ref 7420 and admin_host = ref "127.0.0.1" and admin_port = ref None in
  let endpoint_file = ref None and lifeline = ref None and idle_shutdown_ms = ref 5000 in
  let auth_mode = ref "off" and auth_secret = ref None and auth_jwks_url = ref None in
  let auth_revocation_url = ref None and auth_bind_author = ref false in
  let auth_issuer = ref "uf-local" and auth_audience = ref "recollect" and auth_stream_grant = ref None in
  let stream = ref None and max_connections = ref 128 and drain_ms = ref 1500 in
  let checkpoint_every = ref 0 and keep_checkpoints = ref 3 in
  let max_bytes = ref None and max_segment_bytes = ref None and max_retry_entries = ref (Some 100_000) in
  let max_hot_segments = ref None and incremental_index = ref false in
  let ivf_nlist = ref None and ivf_nprobe = ref None in
  let raft_id = ref None and raft_port = ref 7520 and raft_peers = ref [] in
  let raft_lineage = ref None and raft_compact_after = ref None and raft_fault_api = ref false in
  let raft_tls_ca = ref None and raft_tls_cert = ref None and raft_tls_key = ref None in
  let raft_tick_ms = ref None and raft_election_ticks = ref None and raft_heartbeat_ticks = ref None in
  let raft_write_timeout_ms = ref None and raft_read_timeout_ms = ref None in
  let otel_endpoint = ref (Sys.getenv_opt "OTEL_EXPORTER_OTLP_ENDPOINT") and otel_interval_ms = ref 5000 in
  let specs =
    [
      ("--host", Arg.Set_string host, "ADDRESS Listen address (default: 127.0.0.1)");
      ("--dir", Arg.Set_string dir, "PATH Store directory");
      ("--port", Arg.Set_int port, "PORT HTTP listen port (default: 7420)");
      ("--endpoint-file", Arg.String (fun s -> endpoint_file := Some s), "PATH Atomically write bound endpoint JSON on ready");
      ("--lifeline", Arg.String (fun s -> lifeline := Some s), "PATH Unix socket lifeline; exit after idle grace when 0 clients");
      ("--idle-shutdown-ms", Arg.Set_int idle_shutdown_ms, "MS Idle grace before lifeline shutdown (default: 5000)");
      ("--admin-host", Arg.Set_string admin_host, "ADDRESS Separate admin listener host (default: 127.0.0.1)");
      ("--admin-port", Arg.Int (fun n -> admin_port := Some n), "PORT Separate listener for /v1/raft/*, /v1/otel/*, /v1/verify");
      ("--auth-mode", Arg.Set_string auth_mode, "MODE Grant auth mode: off | dev-hs256 | oidc-jwks (default: off)");
      ("--auth-secret", Arg.String (fun s -> auth_secret := Some s), "SECRET HS256 signing secret >= 32 bytes (or UF_SECRET)");
      ("--auth-jwks-url", Arg.String (fun s -> auth_jwks_url := Some s), "URL_OR_PATH OIDC JWKS endpoint or file for --auth-mode oidc-jwks");
      ("--auth-revocation-url", Arg.String (fun s -> auth_revocation_url := Some s), "URL_OR_PATH Optional live revocation list URL or file");
      ("--auth-bind-author", Arg.Set auth_bind_author, "Enforce event author == authenticated JWT sub on writes");
      ("--auth-issuer", Arg.Set_string auth_issuer, "ISS Expected JWT issuer (default: uf-local)");
      ("--auth-audience", Arg.Set_string auth_audience, "AUD Expected JWT audience (default: recollect)");
      ("--auth-stream-grant", Arg.String (fun s -> auth_stream_grant := Some s), "GRANT Optional extra stream grant required on data routes");
      ("--max-connections", Arg.Set_int max_connections, "N Max concurrent HTTP connections before 503 backpressure (default: 128)");
      ("--drain-ms", Arg.Set_int drain_ms, "MS Graceful Raft drain and leader step-down timeout on shutdown (default: 1500)");
      ("--checkpoint-every", Arg.Set_int checkpoint_every, "N Auto-save a durable checkpoint every N committed LSNs, 0=off (default: 0)");
      ("--keep-checkpoints", Arg.Set_int keep_checkpoints, "K Number of newest checkpoints to retain when pruning (default: 3)");
      ("--stream", Arg.String (fun s -> stream := Some s), "NAME Stream identifier (default: existing or uf.events)");
      ("--max-bytes", Arg.Int (fun n -> max_bytes := Some n), "BYTES Store capacity");
      ("--max-segment-bytes", Arg.Int (fun n -> max_segment_bytes := Some n), "BYTES Segment rolling threshold");
      ("--max-retry-entries", Arg.Int (fun n -> max_retry_entries := if n <= 0 then None else Some n), "N Max in-memory retry_table entries, 0=unlimited (default: 100000)");
      ("--hot-segments", Arg.Int (fun n -> max_hot_segments := if n <= 0 then None else Some n), "N Keep newest N segments hot in RAM; evict older sealed segments to disk (default: all hot)");
      ("--incremental-index", Arg.Set incremental_index, "Use copy-on-write incremental delta overlays for live walk/search index updates");
      ("--vector-ivf-nlist", Arg.Int (fun n -> ivf_nlist := if n <= 0 then None else Some n), "N Opt-in coarse binary IVF centroid count for >=16K vector search (default: off/exact)");
      ("--vector-ivf-nprobe", Arg.Int (fun n -> ivf_nprobe := if n <= 0 then None else Some n), "P Number of binary IVF buckets to probe per query (default: sqrt(nlist))");
      ("--raft-id", Arg.String (fun s -> raft_id := Some (parse_raft_id s)), "ID Raft node ID or 'auto' (enables UFS-RAFT-1 mode)");
      ("--raft-port", Arg.Set_int raft_port, "PORT Dedicated Raft peer TCP port (default: 7520)");
      ("--raft-lineage", Arg.String (fun s -> raft_lineage := Some s), "LINEAGE Cluster-wide shared UFS lineage");
      ("--raft-peers", Arg.String (fun s -> raft_peers := List.map raft_peer (String.split_on_char ',' s)), "ENSEMBLE Raft peers id@host:port,...");
      ("--raft-tls-ca", Arg.String (fun s -> raft_tls_ca := Some s), "PATH Cluster CA PEM for Raft peer mutual X.509 authentication");
      ("--raft-tls-cert", Arg.String (fun s -> raft_tls_cert := Some s), "PATH Node X.509 PEM certificate with SPIFFE lineage/node SAN");
      ("--raft-tls-key", Arg.String (fun s -> raft_tls_key := Some s), "PATH Node RSA private key PEM for Raft peer mTLS");
      ("--raft-compact-after", Arg.Int (fun n -> raft_compact_after := Some n), "N Compact Raft WAL after N applied entries");
      ("--raft-tick-ms", Arg.Int (fun n -> raft_tick_ms := Some n), "MS Raft logical tick interval in ms (default: 50)");
      ("--raft-election-ticks", Arg.Int (fun n -> raft_election_ticks := Some n), "N Election timeout in Raft ticks (default: 10)");
      ("--raft-heartbeat-ticks", Arg.Int (fun n -> raft_heartbeat_ticks := Some n), "N Leader heartbeat interval in Raft ticks (default: 2)");
      ("--raft-write-timeout-ms", Arg.Int (fun n -> raft_write_timeout_ms := Some n), "MS Proposal/conf-change commit timeout in ms (default: 3000)");
      ("--raft-read-timeout-ms", Arg.Int (fun n -> raft_read_timeout_ms := Some n), "MS Linearizable ReadIndex timeout in ms (default: 2000)");
      ("--raft-fault-api", Arg.Set raft_fault_api, "Enable live Raft fault injection HTTP endpoint");
      ("--otel-endpoint", Arg.String (fun s -> otel_endpoint := Some s), "URL OpenTelemetry OTLP/HTTP endpoint (or OTEL_EXPORTER_OTLP_ENDPOINT)");
      ("--otel-interval-ms", Arg.Set_int otel_interval_ms, "MS OTLP push export interval in ms (default: 5000)");
    ]
  in
  Arg.parse specs (fun s -> raise (Arg.Bad ("unexpected positional argument: " ^ s)))
    "recollectd [--dir PATH] [--port PORT] [--raft-id ID --raft-port PORT --raft-lineage L --raft-peers ...]";
  let auth = build_auth ~mode:!auth_mode ~secret:!auth_secret ~jwks_url:!auth_jwks_url
    ~revocation_url:!auth_revocation_url ~issuer:!auth_issuer ~audience:!auth_audience
    ~stream_grant:!auth_stream_grant ~bind_author:!auth_bind_author in
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  start ~dir:!dir ~host:!host ~port:!port ~admin_host:!admin_host ~admin_port:!admin_port ~auth
    ~max_connections:!max_connections ~drain_ms:!drain_ms ~endpoint_file:!endpoint_file
    ~lifeline:!lifeline ~idle_shutdown_ms:!idle_shutdown_ms ~checkpoint_every:!checkpoint_every
    ~keep_checkpoints:!keep_checkpoints ~stream:!stream ~max_bytes:!max_bytes
    ~max_segment_bytes:!max_segment_bytes ~max_retry_entries:!max_retry_entries
    ~max_hot_segments:!max_hot_segments ~incremental_index:!incremental_index
    ~ivf_nlist:!ivf_nlist ~ivf_nprobe:!ivf_nprobe
    ~raft_id:!raft_id ~raft_port:!raft_port ~raft_peers:!raft_peers
    ~raft_lineage:!raft_lineage ~raft_compact_after:!raft_compact_after
    ~raft_fault_api:!raft_fault_api ~raft_tick_ms:!raft_tick_ms
    ~raft_election_ticks:!raft_election_ticks ~raft_heartbeat_ticks:!raft_heartbeat_ticks
    ~raft_write_timeout_ms:!raft_write_timeout_ms ~raft_read_timeout_ms:!raft_read_timeout_ms
    ~raft_tls_ca:!raft_tls_ca ~raft_tls_cert:!raft_tls_cert ~raft_tls_key:!raft_tls_key
    ~otel_endpoint:!otel_endpoint ~otel_interval_ms:!otel_interval_ms
