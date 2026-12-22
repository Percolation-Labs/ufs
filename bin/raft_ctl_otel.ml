(* OpenTelemetry OTLP metrics & traces CLI inspection helpers. *)

open Raft_ctl_http

let print_otel_metrics_summary b =
  match jparse b with
  | None -> print_endline b
  | Some j ->
      List.iter (fun rm ->
          List.iter (fun sm ->
              List.iter (fun m ->
                  let name = Option.value (jstr "name" m) ~default:"?" in
                  let dps = match jfield "gauge" m with Some g -> jlist "dataPoints" g
                    | None -> (match jfield "sum" m with Some s -> jlist "dataPoints" s | None -> []) in
                  List.iter (fun dp ->
                      let v = Option.value (jstr "asInt" dp) ~default:"?" in
                      let attrs = jlist "attributes" dp |> List.filter_map (fun a ->
                          match (jstr "key" a, jfield "value" a) with
                          | Some k, Some vj -> Option.map (fun sv -> k ^ "=" ^ sv) (jstr "stringValue" vj)
                          | _ -> None) in
                      let label = if attrs = [] then "" else " {" ^ String.concat "," attrs ^ "}" in
                      Printf.printf "  %-34s%s = %s\n" name label v) dps)
                (jlist "metrics" sm))
            (jlist "scopeMetrics" rm))
        (jlist "resourceMetrics" j)

let print_otel_traces_summary b =
  match jparse b with
  | None -> print_endline b
  | Some j ->
      Printf.printf "  %-22s %-10s %-8s %-10s %s\n" "SPAN" "TRACE" "STATUS" "DUR_MS" "ATTRIBUTES";
      List.iter (fun rs ->
          List.iter (fun ss ->
              List.iter (fun sp ->
                  let name = Option.value (jstr "name" sp) ~default:"?" in
                  let tid = Option.value (jstr "traceId" sp) ~default:"" in
                  let short_tid = if String.length tid >= 8 then String.sub tid 0 8 else tid in
                  let s_ns = Option.bind (jstr "startTimeUnixNano" sp) Int64.of_string_opt |> Option.value ~default:0L in
                  let e_ns = Option.bind (jstr "endTimeUnixNano" sp) Int64.of_string_opt |> Option.value ~default:0L in
                  let dur_ms = Int64.to_float (Int64.sub e_ns s_ns) /. 1e6 in
                  let ok_s = match Option.bind (jfield "status" sp) (jint64 "code") with Some 1L -> "OK" | _ -> "ERR" in
                  let attrs = jlist "attributes" sp |> List.filter_map (fun a ->
                      match (jstr "key" a, jfield "value" a) with
                      | Some k, Some vj -> (match jstr "stringValue" vj with Some s -> Some (k ^ "=" ^ s)
                          | None -> Option.map (fun s -> k ^ "=" ^ s) (jstr "intValue" vj))
                      | _ -> None) in
                  Printf.printf "  %-22s %-10s %-8s %-10.2f %s\n" name short_tid ok_s dur_ms (String.concat " " attrs))
                (jlist "spans" ss))
            (jlist "scopeSpans" rs))
        (jlist "resourceSpans" j)

let cmd_otel nodes ~node_opt ~show_traces ~raw =
  let targets = match node_opt with
    | None -> nodes
    | Some id -> (match List.find_opt (fun n -> n.id = id) nodes with Some n -> [ n ] | None -> fail (Printf.sprintf "node %d not found" id))
  in
  let path = if show_traces then "/v1/otel/traces" else "/v1/otel/metrics" in
  List.iter (fun n ->
      let host, port = endpoint_for n path in
      Printf.printf "=== node %d (%s:%d) %s ===\n" n.id host port path;
      match http_req ~timeout:2.0 n ~meth:"GET" ~path () with
      | Ok (200, b) ->
          if raw then (print_endline b; flush stdout)
          else if show_traces then (print_otel_traces_summary b; flush stdout)
          else (print_otel_metrics_summary b; flush stdout)
      | Ok (c, b) -> Printf.printf "HTTP %d: %s\n%!" c b
      | Error e -> Printf.printf "ERROR: %s\n%!" e) targets
