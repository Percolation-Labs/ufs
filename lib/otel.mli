(** Pure-OCaml OpenTelemetry (OTLP/HTTP JSON) metrics and tracing exporter.

    Produces standard OTLP/HTTP JSON payloads ([ExportMetricsServiceRequest]
    and [ExportTraceServiceRequest]) with zero external dependencies, supports
    W3C [traceparent] propagation across HTTP handlers, retains a bounded
    in-memory ring of recent spans for live inspection, and pushes batches
    asynchronously to an OpenTelemetry Collector when configured. *)

type attr_val =
  [ `Str of string
  | `Int of int64
  | `Bool of bool ]

type attr = string * attr_val

type span = {
  trace_id : string;
  span_id : string;
  parent_span_id : string option;
  name : string;
  kind : int;
  start_ns : int64;
  end_ns : int64;
  ok : bool;
  status_msg : string;
  attrs : attr list;
}

type tracer
type exporter

val now_ns : unit -> int64
val parse_traceparent : (string * string) list -> (string * string) option

val with_request_headers : (string * string) list -> (unit -> 'a) -> 'a
(** Bind any W3C [traceparent] header (or a freshly generated root trace/span
    context when absent) on the current thread for the duration of [f] so
    nested spans created inside [f] share [trace_id] and link via
    [parent_span_id]. *)

val create_tracer : ?scope:string -> resource_attrs:attr list -> unit -> tracer

val new_span_id : tracer -> string
(** Allocate a fresh 8-byte hex span ID for parent-child span nesting. *)

val with_child_span : tracer -> span_id:string -> (unit -> 'a) -> 'a
(** Bind [span_id] as the parent span on the current thread (preserving the
    active [trace_id] or generating one) for the duration of [f]. *)

val record_span :
  tracer ->
  ?parent:(string * string) ->
  ?span_id:string ->
  name:string ->
  ?kind:int ->
  start_ns:int64 ->
  ok:bool ->
  ?status_msg:string ->
  attrs:attr list ->
  unit ->
  unit

val recent_traces_json : tracer -> Http_json.json
(** OTLP [ExportTraceServiceRequest] JSON for the most recent buffered spans. *)

val gauge_int : name:string -> ?unit_:string -> ?attrs:attr list -> int64 -> Http_json.json
val sum_int : name:string -> ?unit_:string -> ?attrs:attr list -> int64 -> Http_json.json

val metrics_payload :
  ?scope:string -> resource_attrs:attr list -> Http_json.json list -> Http_json.json
(** OTLP [ExportMetricsServiceRequest] JSON wrapping metric descriptors. *)

val start_exporter :
  endpoint:string ->
  interval_ms:int ->
  tracer:tracer ->
  metrics_fn:(unit -> Http_json.json) ->
  (exporter, string) result
(** Start a non-blocking background thread pushing OTLP/HTTP JSON to
    [<endpoint>/v1/metrics] and [<endpoint>/v1/traces]. *)

val stop_exporter : exporter -> unit
