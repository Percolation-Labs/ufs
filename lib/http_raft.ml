(* HTTP Raft control, membership, snapshot and fault-injection endpoints. *)

open Http_types
open Http_json
open Http_response

type full_status = Http_raft_types.full_status = {
  node_id : Raft_core.node_id;
  role : Raft_core.role;
  leader : Raft_core.node_id option;
  term : Raft_core.term;
  commit : Raft_core.index;
  applied : Raft_core.index;
  wal_first_index : Raft_core.index;
  wal_last_index : Raft_core.index;
  voters : Raft_core.node_id list;
  learners : Raft_core.node_id list;
  peers : Raft_transport.peer list;
  lineage : string;
  committed_lsn : int64;
  record_count : int;
  disk_bytes : int;
  snapshot_index : Raft_core.index;
  leader_changes : int;
  proposals_ok : int;
  proposals_failed : int;
  reads_ok : int;
  reads_failed : int;
  snapshots_exported : int;
  snapshots_installed : int;
  fault_api_enabled : bool;
  faults : Raft_transport.fault_config;
}

type ops = {
  full_status : unit -> full_status;
  ready_check : unit -> (unit, string) result;
  otel_traces : unit -> Http_json.json;
  transfer_leader : target_id:Raft_core.node_id -> (unit, string) result;
  drain : ?timeout_ms:int -> unit -> (Raft_core.node_id option, string) result;
  trigger_snapshot : unit -> (Raft_core.snapshot_meta, string) result;
  propose_conf_change :
    action:[ `Add_learner | `Add_voter | `Remove_node ] ->
    node_id:Raft_core.node_id ->
    host:string option ->
    raft_port:int option ->
    (Raft_core.conf_state, string) result;
  set_faults : Raft_transport.fault_config -> (Raft_transport.fault_config, string) result;
  get_faults : unit -> Raft_transport.fault_config;
  fault_api_enabled : unit -> bool;
}

let ( let* ) = Result.bind

let role_to_string = function
  | Raft_core.Leader -> "leader"
  | Raft_core.Follower -> "follower"
  | Raft_core.Candidate -> "candidate"
  | Raft_core.Pre_candidate -> "pre_candidate"

let int64_list_json xs = JArray (List.map (fun n -> JInt n) xs)

let peers_to_json ps =
  JArray (List.map (fun (p : Raft_transport.peer) ->
      JObject [ ("id", JInt p.id); ("host", JString p.host); ("port", JInt (Int64.of_int p.port)) ]) ps)

let faults_to_json (f : Raft_transport.fault_config) =
  JObject
    [
      ("blocked_peers", int64_list_json f.blocked_peers);
      ("drop_pct", JInt (Int64.of_int f.drop_pct));
      ("dup_pct", JInt (Int64.of_int f.dup_pct));
      ("delay_ms", JInt (Int64.of_int f.delay_ms));
      ("paused", JBool f.paused);
    ]

let parse_json_obj body =
  match Json_parser.parse body with
  | Ok (JObject fields) -> Ok fields
  | Ok _ -> Error "request body must be a JSON object"
  | Error e -> Error ("invalid JSON: " ^ e)

let parse_int64 name = function
  | JInt n -> Ok n
  | JFloat f when Float.is_finite f && Float.trunc f = f -> Ok (Int64.of_float f)
  | _ -> Error (Printf.sprintf "field '%s' must be an integer" name)

let parse_pos_id name v =
  let* n = parse_int64 name v in
  if n > 0L then Ok n else Error (Printf.sprintf "field '%s' must be a positive integer" name)

let opt_bool fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JBool b) -> Ok (Some b)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a boolean" name)

let opt_int_range fields name ~lo ~hi =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some v ->
      let* n = parse_int64 name v in
      let i = Int64.to_int n in
      if n >= Int64.of_int lo && n <= Int64.of_int hi then Ok (Some i)
      else Error (Printf.sprintf "field '%s' must be between %d and %d" name lo hi)

let opt_string fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JString s) -> Ok (Some s)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)

let opt_id_list fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JArray items) ->
      let rec loop acc = function
        | [] -> Ok (Some (List.rev acc))
        | x :: xs ->
            let* id = parse_pos_id name x in
            loop (id :: acc) xs
      in
      loop [] items
  | Some _ -> Error (Printf.sprintf "field '%s' must be an array of positive integers" name)

let service_unavailable msg =
  json_response ~status:503 ~reason:"Service Unavailable" (JObject [ ("ok", JBool false); ("error", JString msg) ])

let handle_status ops =
  let st = ops.full_status () in
  let leader = match st.leader with Some id -> JInt id | None -> JNull in
  json_response
    (JObject
       [
         ("node_id", JInt st.node_id);
         ("role", JString (role_to_string st.role));
         ("leader", leader);
         ("term", JInt st.term);
         ("commit", JInt st.commit);
         ("applied", JInt st.applied);
         ("wal_first_index", JInt st.wal_first_index);
         ("wal_last_index", JInt st.wal_last_index);
         ("voters", int64_list_json st.voters);
         ("learners", int64_list_json st.learners);
         ("peers", peers_to_json st.peers);
         ("lineage", JString st.lineage);
         ("committed_lsn", JInt st.committed_lsn);
         ("record_count", JInt (Int64.of_int st.record_count));
         ("disk_bytes", JInt (Int64.of_int st.disk_bytes));
         ("snapshot_index", JInt st.snapshot_index);
         ("leader_changes", JInt (Int64.of_int st.leader_changes));
         ("proposals_ok", JInt (Int64.of_int st.proposals_ok));
         ("proposals_failed", JInt (Int64.of_int st.proposals_failed));
         ("reads_ok", JInt (Int64.of_int st.reads_ok));
         ("reads_failed", JInt (Int64.of_int st.reads_failed));
         ("snapshots_exported", JInt (Int64.of_int st.snapshots_exported));
         ("snapshots_installed", JInt (Int64.of_int st.snapshots_installed));
         ("fault_api_enabled", JBool st.fault_api_enabled);
         ("faults", faults_to_json st.faults);
       ])

let handle_transfer_leader ops (req : request) =
  let parsed =
    let* fields = parse_json_obj req.body in
    match List.assoc_opt "target_id" fields with
    | None -> Error "missing required field 'target_id'"
    | Some v -> parse_pos_id "target_id" v
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok target_id -> (
      match ops.transfer_leader ~target_id with
      | Ok () -> json_response (JObject [ ("ok", JBool true); ("target_id", JInt target_id) ])
      | Error msg -> service_unavailable msg)

let handle_drain ops (req : request) =
  let parsed =
    if String.trim req.body = "" then Ok None
    else let* fields = parse_json_obj req.body in opt_int_range fields "timeout_ms" ~lo:0 ~hi:60000
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok timeout_ms -> (
      match ops.drain ?timeout_ms () with
      | Ok lid ->
          json_response (JObject [ ("ok", JBool true); ("draining", JBool true);
                                   ("leader", Option.fold ~none:JNull ~some:(fun id -> JInt id) lid) ])
      | Error msg -> service_unavailable msg)

let handle_snapshot ops (req : request) =
  let ok_body =
    if String.trim req.body = "" then Ok ()
    else match parse_json_obj req.body with Ok _ -> Ok () | Error e -> Error e
  in
  match ok_body with
  | Error msg -> bad_request msg
  | Ok () -> (
      match ops.trigger_snapshot () with
      | Error msg -> service_unavailable msg
      | Ok meta ->
          json_response
            (JObject
               [
                 ("ok", JBool true);
                 ("index", JInt meta.index);
                 ("term", JInt meta.term);
                 ("committed_lsn", JInt meta.committed_lsn);
                 ("manifest_digest", JString meta.manifest_digest);
               ]))

let handle_conf_change ops (req : request) =
  let parsed =
    let* fields = parse_json_obj req.body in
    let* action =
      match List.assoc_opt "action" fields with
      | Some (JString "add_learner") -> Ok `Add_learner
      | Some (JString "add_voter") -> Ok `Add_voter
      | Some (JString "remove_node") -> Ok `Remove_node
      | _ -> Error "field 'action' must be 'add_learner', 'add_voter', or 'remove_node'"
    in
    let* node_id =
      match List.assoc_opt "node_id" fields with
      | None -> Error "missing required field 'node_id'"
      | Some v -> parse_pos_id "node_id" v
    in
    let* host = opt_string fields "host" in
    let* raft_port = opt_int_range fields "raft_port" ~lo:1 ~hi:65535 in
    Ok (action, node_id, host, raft_port)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (action, node_id, host, raft_port) -> (
      match ops.propose_conf_change ~action ~node_id ~host ~raft_port with
      | Ok cs ->
          json_response
            (JObject
               [
                 ("ok", JBool true);
                 ("voters", int64_list_json cs.voters);
                 ("learners", int64_list_json cs.learners);
               ])
      | Error "conf change in progress" ->
          json_response ~status:409 ~reason:"Conflict"
            (JObject [ ("ok", JBool false); ("error", JString "conf change in progress") ])
      | Error msg -> service_unavailable msg)

let handle_faults ops (req : request) =
  if not (ops.fault_api_enabled ()) then
    json_response ~status:403 ~reason:"Forbidden"
      (JObject [ ("error", JString "fault API disabled") ])
  else
    let parsed =
      let* fields = parse_json_obj req.body in
      let* reset_opt = opt_bool fields "reset" in
      let base =
        if Option.value reset_opt ~default:false then Raft_transport.default_faults
        else ops.get_faults ()
      in
      let* blocked = opt_id_list fields "blocked_peers" in
      let* drop_pct = opt_int_range fields "drop_pct" ~lo:0 ~hi:100 in
      let* dup_pct = opt_int_range fields "dup_pct" ~lo:0 ~hi:100 in
      let* delay_ms = opt_int_range fields "delay_ms" ~lo:0 ~hi:600000 in
      let* paused = opt_bool fields "paused" in
      Ok
        {
          Raft_transport.blocked_peers = Option.value blocked ~default:base.blocked_peers;
          drop_pct = Option.value drop_pct ~default:base.drop_pct;
          dup_pct = Option.value dup_pct ~default:base.dup_pct;
          delay_ms = Option.value delay_ms ~default:base.delay_ms;
          paused = Option.value paused ~default:base.paused;
        }
    in
    match parsed with
    | Error msg -> bad_request msg
    | Ok next -> (
        match ops.set_faults next with
        | Ok updated -> json_response (faults_to_json updated)
        | Error msg ->
            json_response ~status:403 ~reason:"Forbidden"
              (JObject [ ("error", JString msg) ]))

let handle ops (req : request) =
  match (req.meth, req.path) with
  | "GET", "/ready" ->
      let ready_res = ops.ready_check () in
      Some (Http_raft_otel.raft_ready ~ready_res ~status:(ops.full_status ()))
  | "GET", "/v1/otel/metrics" -> Some (Http_raft_otel.raft_metrics_response (ops.full_status ()))
  | "GET", "/v1/otel/traces" -> Some (json_response (ops.otel_traces ()))
  | "GET", "/v1/raft/status" -> Some (handle_status ops)
  | "POST", "/v1/raft/transfer-leader" -> Some (handle_transfer_leader ops req)
  | "POST", "/v1/raft/drain" -> Some (handle_drain ops req)
  | "POST", "/v1/raft/snapshot" -> Some (handle_snapshot ops req)
  | "POST", "/v1/raft/conf-change" -> Some (handle_conf_change ops req)
  | "POST", "/v1/raft/faults" -> Some (handle_faults ops req)
  | _, ("/ready" | "/v1/otel/metrics" | "/v1/otel/traces" | "/v1/raft/status"
       | "/v1/raft/transfer-leader" | "/v1/raft/drain" | "/v1/raft/snapshot"
       | "/v1/raft/conf-change" | "/v1/raft/faults") ->
      Some (method_not_allowed ())
  | _ -> None
