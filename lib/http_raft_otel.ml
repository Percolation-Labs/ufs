(* OpenTelemetry (OTLP/HTTP JSON) metrics/traces and /ready responses. *)

open Http_json
open Http_response

let role_to_string = function
  | Raft_core.Leader -> "leader"
  | Raft_core.Follower -> "follower"
  | Raft_core.Candidate -> "candidate"
  | Raft_core.Pre_candidate -> "pre_candidate"

let single_node_ready store =
  let st = Disk_store.stats store in
  json_response
    (JObject
       [
         ("ready", JBool true);
         ("mode", JString "single");
         ("lineage", JString st.lineage);
         ("committed_lsn", JInt st.committed_lsn);
         ("record_count", JInt (Int64.of_int st.record_count));
       ])

let raft_ready ~ready_res ~(status : Http_raft_types.full_status) =
  let leader = match status.leader with Some id -> JInt id | None -> JNull in
  match ready_res with
  | Ok () ->
      json_response
        (JObject
           [
             ("ready", JBool true);
             ("mode", JString "raft");
             ("node_id", JInt status.node_id);
             ("role", JString (role_to_string status.role));
             ("leader", leader);
             ("term", JInt status.term);
             ("commit", JInt status.commit);
             ("applied", JInt status.applied);
             ("committed_lsn", JInt status.committed_lsn);
           ])
  | Error reason ->
      json_response ~status:503 ~reason:"Service Unavailable"
        (JObject
           [
             ("ready", JBool false);
             ("mode", JString "raft");
             ("node_id", JInt status.node_id);
             ("role", JString (role_to_string status.role));
             ("leader", leader);
             ("term", JInt status.term);
             ("reason", JString reason);
           ])

let service_name () =
  match Sys.getenv_opt "OTEL_SERVICE_NAME" with
  | Some s when String.trim s <> "" -> String.trim s
  | _ -> "recollectd"

let single_resource_attrs (st : Disk_store.stats) : Otel.attr list =
  [
    ("service.name", `Str (service_name ()));
    ("service.instance.id", `Str "single");
    ("recollect.mode", `Str "single");
    ("recollect.lineage", `Str st.lineage);
  ]

let raft_resource_attrs ~node_id ~lineage : Otel.attr list =
  [
    ("service.name", `Str (service_name ()));
    ("service.instance.id", `Str (Printf.sprintf "node-%Ld" node_id));
    ("recollect.mode", `Str "raft");
    ("recollect.node_id", `Int node_id);
    ("recollect.lineage", `Str lineage);
  ]

let single_node_metrics_json store =
  let st = Disk_store.stats store in
  Otel.metrics_payload ~scope:"recollect.store" ~resource_attrs:(single_resource_attrs st)
    [
      Otel.gauge_int ~name:"recollect.up" 1L;
      Otel.gauge_int ~name:"recollect.store.committed_lsn" st.committed_lsn;
      Otel.gauge_int ~name:"recollect.store.records" (Int64.of_int st.record_count);
      Otel.gauge_int ~name:"recollect.store.disk_bytes" ~unit_:"By" (Int64.of_int st.disk_bytes);
    ]

let raft_metrics_json (st : Http_raft_types.full_status) =
  let lid = Option.value st.leader ~default:0L in
  let of_int = Int64.of_int in
  Otel.metrics_payload ~resource_attrs:(raft_resource_attrs ~node_id:st.node_id ~lineage:st.lineage)
    [
      Otel.gauge_int ~name:"recollect.up" 1L;
      Otel.gauge_int ~name:"recollect.raft.role" ~attrs:[ ("role", `Str (role_to_string st.role)) ] 1L;
      Otel.gauge_int ~name:"recollect.raft.term" st.term;
      Otel.gauge_int ~name:"recollect.raft.leader_id" lid;
      Otel.gauge_int ~name:"recollect.raft.commit_index" st.commit;
      Otel.gauge_int ~name:"recollect.raft.applied_index" st.applied;
      Otel.gauge_int ~name:"recollect.raft.wal.first_index" st.wal_first_index;
      Otel.gauge_int ~name:"recollect.raft.wal.last_index" st.wal_last_index;
      Otel.gauge_int ~name:"recollect.raft.snapshot_index" st.snapshot_index;
      Otel.gauge_int ~name:"recollect.raft.voters" (of_int (List.length st.voters));
      Otel.gauge_int ~name:"recollect.raft.learners" (of_int (List.length st.learners));
      Otel.gauge_int ~name:"recollect.raft.peers" (of_int (List.length st.peers));
      Otel.sum_int ~name:"recollect.raft.leader_changes" (of_int st.leader_changes);
      Otel.sum_int ~name:"recollect.raft.proposals" ~attrs:[ ("outcome", `Str "ok") ] (of_int st.proposals_ok);
      Otel.sum_int ~name:"recollect.raft.proposals" ~attrs:[ ("outcome", `Str "error") ] (of_int st.proposals_failed);
      Otel.sum_int ~name:"recollect.raft.read_barriers" ~attrs:[ ("outcome", `Str "ok") ] (of_int st.reads_ok);
      Otel.sum_int ~name:"recollect.raft.read_barriers" ~attrs:[ ("outcome", `Str "error") ] (of_int st.reads_failed);
      Otel.sum_int ~name:"recollect.raft.snapshots" ~attrs:[ ("direction", `Str "exported") ] (of_int st.snapshots_exported);
      Otel.sum_int ~name:"recollect.raft.snapshots" ~attrs:[ ("direction", `Str "installed") ] (of_int st.snapshots_installed);
      Otel.gauge_int ~name:"recollect.store.committed_lsn" st.committed_lsn;
      Otel.gauge_int ~name:"recollect.store.records" (of_int st.record_count);
      Otel.gauge_int ~name:"recollect.store.disk_bytes" ~unit_:"By" (of_int st.disk_bytes);
      Otel.gauge_int ~name:"recollect.raft.fault.paused" (if st.faults.paused then 1L else 0L);
      Otel.gauge_int ~name:"recollect.raft.fault.drop_pct" (of_int st.faults.drop_pct);
      Otel.gauge_int ~name:"recollect.raft.fault.delay_ms" ~unit_:"ms" (of_int st.faults.delay_ms);
      Otel.gauge_int ~name:"recollect.raft.fault.blocked_peers" (of_int (List.length st.faults.blocked_peers));
    ]

let single_node_metrics_response store = json_response (single_node_metrics_json store)
let raft_metrics_response st = json_response (raft_metrics_json st)
let raft_traces_response tracer = json_response (Otel.recent_traces_json tracer)
