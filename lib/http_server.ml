(* HTTP endpoint dispatcher and TCP listener for a live Recollect store. *)

type request = Http_types.request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = Http_types.response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

type backend = Http_types.backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
  read_barrier : unit -> (unit, string) result;
  require_request_id : bool;
  with_store : 'a. (Disk_store.t -> 'a) -> 'a;
  raft_admin : request -> response option;
}

open Http_response
open Http_read
open Http_views
open Http_write

let is_stale_opt_in (req : request) =
  match List.assoc_opt "stale" req.query with
  | Some ("true" | "1") -> true
  | _ -> false

let guarded_read (backend : backend) req f =
  if is_stale_opt_in req then backend.with_store f
  else
    match backend.read_barrier () with
    | Ok () -> backend.with_store f
    | Error reason ->
        json_response ~status:503 ~reason:"Service Unavailable"
          (Http_json.JObject
             [ ("outcome", Http_json.JString "unresolved"); ("error", Http_json.JString reason) ])

let handle_request_with ?backend ?(auth = Grant_auth.off) ?(surface = Grant_auth.All) ~index_for ~vectors_for ~cache_for store (req : request) =
  Otel.with_request_headers req.headers (fun () ->
  match Grant_auth.authorize auth ~surface req with
  | Error resp -> resp
  | Ok actor ->
  let backend = Option.value backend ~default:(Http_types.local_backend store) in
  if String.starts_with ~prefix:"/v1/raft/" req.path then
    match backend.raft_admin req with
    | Some resp -> resp
    | None -> not_found ()
  else
  match (req.meth, req.path) with
  | "GET", "/" ->
      {
        status = 200;
        reason = "OK";
        content_type = "text/html; charset=utf-8";
        body = Http_console.html;
      }
  | "GET", "/health" -> backend.with_store handle_health
  | "GET", "/ready" -> (
      match backend.raft_admin req with
      | Some resp -> resp
      | None -> backend.with_store Http_raft_otel.single_node_ready)
  | "GET", "/v1/otel/metrics" -> (
      match backend.raft_admin req with
      | Some resp -> resp
      | None -> backend.with_store Http_raft_otel.single_node_metrics_response)
  | "GET", "/v1/otel/traces" -> (
      match backend.raft_admin req with
      | Some resp -> resp
      | None ->
          backend.with_store (fun s ->
              let tr =
                Otel.create_tracer ~scope:"recollect.store"
                  ~resource_attrs:(Http_raft_otel.single_resource_attrs (Disk_store.stats s)) ()
              in
              Http_raft_otel.raft_traces_response tr))
  | "POST", "/v1/append" -> handle_append ?actor ~bind_author:auth.Grant_auth.bind_author backend store req
  | "POST", "/v1/append-batch" -> handle_append_batch ?actor ~bind_author:auth.Grant_auth.bind_author backend store req
  | "GET", "/v1/entity" -> guarded_read backend req (fun s -> handle_entity s req)
  | "GET", "/v1/keys" -> guarded_read backend req (fun s -> handle_keys s req)
  | "GET", "/v1/catalog" -> guarded_read backend req (fun s -> Http_walk.handle_catalog ~cache:(cache_for s) (index_for s) ~vectors:(vectors_for s) s req)
  | "GET", "/v1/index" -> guarded_read backend req (fun s -> handle_index ~cache:(cache_for s) (index_for s) s req)
  | "POST", "/v1/index/search" -> guarded_read backend req (fun s -> Http_vector.handle_index_search ~cache:(cache_for s) (vectors_for s) s req)
  | "GET", "/v1/vectors" -> guarded_read backend req (fun s -> Http_vector.handle_vectors_list (vectors_for s) s)
  | "POST", "/v1/vectors" ->
      let vecs, default_stream = backend.with_store (fun s -> (vectors_for s, (Disk_store.stats s).stream)) in
      Http_vector.handle_vectors_upsert vecs ~default_stream req
  | "GET", "/v1/graph" -> guarded_read backend req (fun s -> handle_graph ~cache:(cache_for s) s req)
  | "POST", "/v1/graph/expand" -> guarded_read backend req (fun s -> Http_vector.handle_graph_expand ~cache:(cache_for s) (vectors_for s) s req)
  | "POST", "/v1/semantic/join" -> guarded_read backend req (fun s -> Http_semantic.handle_semantic_join ~cache:(cache_for s) ?actor backend s req)
  | "POST", "/v1/semantic/expand" -> guarded_read backend req (fun s -> Http_semantic.handle_semantic_expand ~cache:(cache_for s) ?actor backend s req)
  | "POST", "/v1/ask" -> guarded_read backend req (fun s -> Http_ask.handle_ask ~cache:(cache_for s) (vectors_for s) s req)
  | "GET", "/v1/checkpoints" -> guarded_read backend req handle_checkpoints_list
  | "POST", "/v1/checkpoint" -> guarded_read backend req (fun s -> handle_checkpoint_save s req)
  | "GET", "/v1/history" -> guarded_read backend req (fun s -> handle_history s req)
  | "GET", "/v1/reconstruct" -> guarded_read backend req (fun s -> handle_reconstruct ~cache:(cache_for s) s req)
  | "GET", "/v1/replay" -> guarded_read backend req (fun s -> handle_replay s req)
  | "GET", "/v1/verify" -> handle_verify backend
  | _, ("/" | "/health" | "/ready" | "/v1/otel/metrics" | "/v1/otel/traces"
       | "/v1/append" | "/v1/append-batch" | "/v1/entity"
       | "/v1/keys" | "/v1/catalog" | "/v1/index" | "/v1/index/search" | "/v1/vectors"
       | "/v1/graph" | "/v1/graph/expand" | "/v1/semantic/join" | "/v1/semantic/expand" | "/v1/ask"
       | "/v1/checkpoints" | "/v1/checkpoint"
       | "/v1/history" | "/v1/reconstruct" | "/v1/replay" | "/v1/verify") ->
      method_not_allowed ()
  | _ -> not_found ())

let vectors_path_for s =
  let dir = Filename.dirname (Disk_store.stats s).segment_path in
  Filename.concat dir "vectors.rcl"

let handle_request ?backend ?index ?vectors ?cache ?auth ?surface store (req : request) =
  let index_for s =
    match index with
    | Some idx when s == store -> idx
    | _ -> Secondary_index_live.create s
  in
  let vectors_for s =
    match vectors with
    | Some v when s == store -> v
    | _ -> Vector_index.create ~path:(vectors_path_for s) ()
  in
  let cache_for s =
    match cache with
    | Some c when s == store -> c
    | _ -> Snapshot_cache.create ~max_entries:1 ()
  in
  handle_request_with ?backend ?auth ?surface ~index_for ~vectors_for ~cache_for store req

let serve ?(host = "127.0.0.1") ?(stop = ref false) ?on_ready ?backend ?auth ?surface
    ?(max_connections = 128) ?(incremental_index = false) ?ivf_nlist ?ivf_nprobe ~port store =
  let idx_mu = Mutex.create () in
  let idx_cache = ref (store, Secondary_index_live.create store) in
  let vec_cache = ref (store, Vector_index.create ~path:(vectors_path_for store) ?ivf_nlist ?ivf_nprobe ()) in
  let snap_cache = ref (store, Snapshot_cache.create ~max_entries:16 ~incremental_index ()) in
  let conn_mu = Mutex.create () and active_conns = ref 0 and reject_conns = ref 0 in
  let max_conns = max 1 max_connections and max_rejectors = 64 in
  let busy_resp =
    json_response ~status:503 ~reason:"Service Unavailable"
      (Http_json.JObject
         [ ("outcome", Http_json.JString "unresolved"); ("error", Http_json.JString "connection limit reached") ])
  in
  let send_busy_and_drain client_fd =
    (try
       Unix.setsockopt_float client_fd Unix.SO_SNDTIMEO 1.0;
       Http_io.send_response client_fd busy_resp
     with Unix.Unix_error _ -> ());
    Http_io.drain_and_close ~max_bytes:262_144 ~timeout_s:0.2 client_fd
  in
  let reject_busy client_fd =
    Mutex.lock conn_mu;
    let offload = if !reject_conns < max_rejectors then (incr reject_conns; true) else false in
    Mutex.unlock conn_mu;
    if offload then
      ignore
        (Thread.create
           (fun () ->
             Fun.protect
               ~finally:(fun () -> Mutex.lock conn_mu; decr reject_conns; Mutex.unlock conn_mu)
               (fun () -> send_busy_and_drain client_fd))
           ())
    else (
      (try
         Unix.setsockopt_float client_fd Unix.SO_SNDTIMEO 0.05;
         Http_io.send_response client_fd busy_resp;
         Unix.shutdown client_fd Unix.SHUTDOWN_SEND
       with Unix.Unix_error _ -> ());
      try Unix.close client_fd with Unix.Unix_error _ -> ())
  in
  let index_for s =
    Mutex.lock idx_mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock idx_mu)
      (fun () ->
        let cur_store, cur_idx = !idx_cache in
        if s == cur_store then cur_idx
        else (
          let next = Secondary_index_live.create s in
          idx_cache := (s, next);
          next))
  in
  let vectors_for s =
    Mutex.lock idx_mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock idx_mu)
      (fun () ->
        let cur_store, cur_vec = !vec_cache in
        if s == cur_store then cur_vec
        else (
          let next = Vector_index.create ~path:(vectors_path_for s) ?ivf_nlist ?ivf_nprobe () in
          vec_cache := (s, next);
          next))
  in
  let cache_for s =
    Mutex.lock idx_mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock idx_mu)
      (fun () ->
        let cur_store, cur_cache = !snap_cache in
        if s == cur_store then cur_cache
        else (
          let next = Snapshot_cache.create ~max_entries:16 ~incremental_index () in
          snap_cache := (s, next);
          next))
  in
  let dispatch = handle_request_with ?backend ?auth ?surface ~index_for ~vectors_for ~cache_for store in
  let addr = Unix.inet_addr_of_string host in
  let server_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close server_fd with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt server_fd Unix.SO_REUSEADDR true;
      Unix.bind server_fd (Unix.ADDR_INET (addr, port));
      Unix.listen server_fd 128;
      let bound_port =
        match Unix.getsockname server_fd with
        | Unix.ADDR_INET (_, p) -> p
        | Unix.ADDR_UNIX _ -> port
      in
      (match on_ready with Some f -> f bound_port | None -> ());
      let rec loop () =
        if !stop then ()
        else
          match Unix.select [ server_fd ] [] [] 0.5 with
          | [], _, _ -> loop ()
          | _ :: _, _, _ -> (
              match Unix.accept server_fd with
              | client_fd, _ ->
                  if backend <> None then (
                    Mutex.lock conn_mu;
                    let admitted =
                      if !active_conns < max_conns then (incr active_conns; true) else false
                    in
                    Mutex.unlock conn_mu;
                    if not admitted then reject_busy client_fd
                    else
                      ignore
                        (Thread.create
                           (fun () ->
                             Fun.protect
                               ~finally:(fun () ->
                                 Mutex.lock conn_mu; decr active_conns; Mutex.unlock conn_mu)
                               (fun () -> Http_io.handle_client dispatch client_fd))
                           ()))
                  else Http_io.handle_client dispatch client_fd;
                  loop ()
              | exception Unix.Unix_error _ -> loop ())
          | exception Unix.Unix_error _ -> loop ()
      in
      loop ())
