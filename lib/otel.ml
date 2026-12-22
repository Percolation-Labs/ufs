(* Pure-OCaml OpenTelemetry (OTLP/HTTP JSON) metrics, tracing & push exporter. *)

open Http_json

type attr_val = [ `Str of string | `Int of int64 | `Bool of bool ]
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

type tracer = {
  mu : Mutex.t;
  rng : Random.State.t;
  scope : string;
  resource_attrs : attr list;
  recent : span Queue.t;
  pending : span Queue.t;
}

type endpoint = { host : string; port : int; base_path : string }

type exporter = {
  stop_flag : bool ref;
  thread : Thread.t;
}

let max_recent_spans = 128
let max_pending_spans = 512

let now_ns () = Int64.of_float (Unix.gettimeofday () *. 1e9)

let ctx_mu = Mutex.create ()
let ctx_tbl : (int, string * string) Hashtbl.t = Hashtbl.create 32
let ctx_rng = Random.State.make_self_init ()

let rand_hex rng bytes =
  let b = Buffer.create (bytes * 2) in
  for _ = 1 to bytes do
    Printf.bprintf b "%02x" (Random.State.int rng 256)
  done;
  Buffer.contents b

let is_hex s =
  let ok = ref true in
  for i = 0 to String.length s - 1 do
    let c = s.[i] in
    if not ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) then
      ok := false
  done;
  !ok

let parse_traceparent headers =
  let find =
    List.find_map
      (fun (k, v) -> if String.lowercase_ascii (String.trim k) = "traceparent" then Some (String.trim v) else None)
      headers
  in
  match find with
  | None -> None
  | Some v -> (
      match String.split_on_char '-' v with
      | [ ver; tid; sid; _flags ]
        when String.length ver = 2 && String.length tid = 32 && String.length sid = 16
             && is_hex tid && is_hex sid ->
          Some (String.lowercase_ascii tid, String.lowercase_ascii sid)
      | _ -> None)

let current_parent () =
  let tid = Thread.id (Thread.self ()) in
  Mutex.lock ctx_mu;
  let r = Hashtbl.find_opt ctx_tbl tid in
  Mutex.unlock ctx_mu;
  r

let with_context pair f =
  let tid = Thread.id (Thread.self ()) in
  Mutex.lock ctx_mu;
  let prev = Hashtbl.find_opt ctx_tbl tid in
  Hashtbl.replace ctx_tbl tid pair;
  Mutex.unlock ctx_mu;
  Fun.protect
    ~finally:(fun () ->
      Mutex.lock ctx_mu;
      (match prev with Some p -> Hashtbl.replace ctx_tbl tid p | None -> Hashtbl.remove ctx_tbl tid);
      Mutex.unlock ctx_mu)
    f

let with_request_headers headers f =
  let pair =
    match parse_traceparent headers with
    | Some p -> p
    | None ->
        Mutex.lock ctx_mu;
        let p = (rand_hex ctx_rng 16, rand_hex ctx_rng 8) in
        Mutex.unlock ctx_mu;
        p
  in
  with_context pair f

let create_tracer ?(scope = "recollect.raft") ~resource_attrs () =
  { mu = Mutex.create (); rng = Random.State.make_self_init ();
    scope; resource_attrs; recent = Queue.create (); pending = Queue.create () }

let new_span_id t =
  Mutex.lock t.mu;
  let id = rand_hex t.rng 8 in
  Mutex.unlock t.mu;
  id

let with_child_span t ~span_id f =
  let trace_id =
    match current_parent () with
    | Some (tid, _) -> tid
    | None ->
        Mutex.lock t.mu;
        let tid = rand_hex t.rng 16 in
        Mutex.unlock t.mu;
        tid
  in
  with_context (trace_id, span_id) f

let record_span t ?parent ?span_id ~name ?(kind = 1) ~start_ns ~ok ?(status_msg = "") ~attrs () =
  let end_ns = max start_ns (now_ns ()) in
  let parent = match parent with Some _ -> parent | None -> current_parent () in
  Mutex.lock t.mu;
  let trace_id, parent_span_id =
    match parent with
    | Some (tid, psid) -> (tid, Some psid)
    | None -> (rand_hex t.rng 16, None)
  in
  let span_id = match span_id with Some s -> s | None -> rand_hex t.rng 8 in
  let sp = { trace_id; span_id; parent_span_id; name; kind; start_ns; end_ns; ok; status_msg; attrs } in
  Queue.push sp t.recent;
  while Queue.length t.recent > max_recent_spans do ignore (Queue.pop t.recent) done;
  if Queue.length t.pending < max_pending_spans then Queue.push sp t.pending;
  Mutex.unlock t.mu

let attr_json (k, v) =
  let jv =
    match v with
    | `Str s -> JObject [ ("stringValue", JString s) ]
    | `Int n -> JObject [ ("intValue", JString (Int64.to_string n)) ]
    | `Bool b -> JObject [ ("boolValue", JBool b) ]
  in
  JObject [ ("key", JString k); ("value", jv) ]

let attrs_json xs = JArray (List.map attr_json xs)

let scope_json_of name = JObject [ ("name", JString name); ("version", JString "1.0.0") ]

let span_json s =
  let base =
    [
      ("traceId", JString s.trace_id);
      ("spanId", JString s.span_id);
      ("name", JString s.name);
      ("kind", JInt (Int64.of_int s.kind));
      ("startTimeUnixNano", JString (Int64.to_string s.start_ns));
      ("endTimeUnixNano", JString (Int64.to_string s.end_ns));
      ("attributes", attrs_json s.attrs);
      ( "status",
        JObject
          ([ ("code", JInt (if s.ok then 1L else 2L)) ]
          @ if s.status_msg <> "" then [ ("message", JString s.status_msg) ] else []) );
    ]
  in
  let fields =
    match s.parent_span_id with
    | Some p -> ("parentSpanId", JString p) :: base
    | None -> base
  in
  JObject fields

let traces_payload ?(scope = "recollect.raft") ~resource_attrs spans =
  JObject [ ("resourceSpans", JArray [ JObject [
    ("resource", JObject [ ("attributes", attrs_json resource_attrs) ]);
    ("scopeSpans", JArray [ JObject [ ("scope", scope_json_of scope); ("spans", JArray (List.map span_json spans)) ] ]) ] ]) ]

let recent_traces_json t =
  Mutex.lock t.mu; let spans = Queue.fold (fun acc s -> s :: acc) [] t.recent |> List.rev in Mutex.unlock t.mu;
  traces_payload ~scope:t.scope ~resource_attrs:t.resource_attrs spans

let drain_pending_spans t =
  Mutex.lock t.mu; let acc = ref [] in
  while not (Queue.is_empty t.pending) do acc := Queue.pop t.pending :: !acc done;
  Mutex.unlock t.mu; List.rev !acc

let data_point ~attrs value =
  JObject ([ ("timeUnixNano", JString (Int64.to_string (now_ns ()))); ("asInt", JString (Int64.to_string value)) ]
           @ if attrs = [] then [] else [ ("attributes", attrs_json attrs) ])

let gauge_int ~name ?(unit_ = "1") ?(attrs = []) value =
  JObject [ ("name", JString name); ("unit", JString unit_); ("gauge", JObject [ ("dataPoints", JArray [ data_point ~attrs value ]) ]) ]

let sum_int ~name ?(unit_ = "1") ?(attrs = []) value =
  JObject [ ("name", JString name); ("unit", JString unit_);
    ("sum", JObject [ ("aggregationTemporality", JInt 2L); ("isMonotonic", JBool true); ("dataPoints", JArray [ data_point ~attrs value ]) ]) ]

let metrics_payload ?(scope = "recollect.raft") ~resource_attrs metrics =
  JObject [ ("resourceMetrics", JArray [ JObject [
    ("resource", JObject [ ("attributes", attrs_json resource_attrs) ]);
    ("scopeMetrics", JArray [ JObject [ ("scope", scope_json_of scope); ("metrics", JArray metrics) ] ]) ] ]) ]

let parse_endpoint raw =
  let s = String.trim raw in
  let rest =
    if String.starts_with ~prefix:"http://" s then String.sub s 7 (String.length s - 7)
    else if String.starts_with ~prefix:"https://" s then ""
    else s
  in
  if rest = "" then Error "OTLP exporter supports http://host:port endpoints"
  else
    let hostport, base_path =
      match String.index_opt rest '/' with
      | None -> (rest, "")
      | Some idx ->
          let p = String.sub rest idx (String.length rest - idx) in
          let p = if String.ends_with ~suffix:"/" p then String.sub p 0 (String.length p - 1) else p in
          (String.sub rest 0 idx, p)
    in
    match String.rindex_opt hostport ':' with
    | None -> Ok { host = hostport; port = 4318; base_path }
    | Some col -> (
        let host = String.sub hostport 0 col
        and port_s = String.sub hostport (col + 1) (String.length hostport - col - 1) in
        match int_of_string_opt port_s with
        | Some port when host <> "" && port > 0 && port <= 65535 -> Ok { host; port; base_path }
        | _ -> Error ("invalid OTLP endpoint: " ^ raw))

let post_otlp ep ~suffix body =
  try
    match Unix.getaddrinfo ep.host (string_of_int ep.port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
    | [] -> ()
    | ai :: _ ->
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
            Unix.setsockopt fd Unix.TCP_NODELAY true;
            Unix.setsockopt_float fd Unix.SO_SNDTIMEO 1.5;
            Unix.setsockopt_float fd Unix.SO_RCVTIMEO 1.5;
            Unix.connect fd ai.ai_addr;
            let path = ep.base_path ^ suffix in
            let req =
              Printf.sprintf
                "POST %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                path ep.host ep.port (String.length body) body
            in
            let rec send off =
              if off < String.length req then
                let k = Unix.write_substring fd req off (String.length req - off) in
                send (off + k)
            in
            send 0;
            let buf = Bytes.create 256 in
            ignore (try Unix.read fd buf 0 256 with _ -> 0))
  with _ -> ()

let start_exporter ~endpoint ~interval_ms ~tracer ~metrics_fn =
  match parse_endpoint endpoint with
  | Error e -> Error e
  | Ok ep ->
      let stop_flag = ref false in
      let sleep_s = float_of_int (max 100 interval_ms) /. 1000.0 in
      let flush_once () =
        (try post_otlp ep ~suffix:"/v1/metrics" (json_to_string (metrics_fn ())) with _ -> ());
        let spans = drain_pending_spans tracer in
        if spans <> [] then
          try post_otlp ep ~suffix:"/v1/traces" (json_to_string (traces_payload ~scope:tracer.scope ~resource_attrs:tracer.resource_attrs spans))
          with _ -> ()
      in
      let thread =
        Thread.create
          (fun () ->
            while not !stop_flag do
              flush_once ();
              let deadline = Unix.gettimeofday () +. sleep_s in
              while (not !stop_flag) && Unix.gettimeofday () < deadline do
                Thread.delay (min 0.05 (max 0.01 (deadline -. Unix.gettimeofday ())))
              done
            done;
            flush_once ())
          ()
      in
      Ok { stop_flag; thread }

let stop_exporter exp =
  exp.stop_flag := true;
  try Thread.join exp.thread with _ -> ()
