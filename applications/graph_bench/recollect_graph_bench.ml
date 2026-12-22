(* CLI entry point for Recollect Kafka-throughput firehose + playable temporal
   graph construction benchmark. *)

open Recollect
open Http_json
open Graph_bench_lib

let usage () =
  Printf.eprintf
    "Usage: recollect_graph_bench [--url URL | --nodes URL1,URL2,...] [--events N]\n\
    \                             [--batch-size B] [--workers W] [--dup-pct P]\n\
    \                             [--retro-pct P] [--seed S] [--token TOK] [--json]\n%!";
  exit 2

let parse_args () =
  let nodes = ref [ "http://127.0.0.1:7420" ] in
  let events = ref 5000 in
  let batch_size = ref 50 in
  let workers = ref 4 in
  let dup_pct = ref 5 in
  let retro_pct = ref 10 in
  let seed = ref 42 in
  let token = ref (Bench_http.env_token ()) in
  let json_out = ref false in
  let rec loop = function
    | [] -> ()
    | ("--help" | "-h") :: _ -> usage ()
    | "--url" :: u :: rest -> nodes := [ u ]; loop rest
    | "--nodes" :: s :: rest ->
        nodes := String.split_on_char ',' s |> List.map String.trim |> List.filter (( <> ) "");
        loop rest
    | "--events" :: n :: rest -> events := int_of_string n; loop rest
    | "--batch-size" :: n :: rest -> batch_size := int_of_string n; loop rest
    | "--workers" :: n :: rest -> workers := int_of_string n; loop rest
    | "--dup-pct" :: n :: rest -> dup_pct := int_of_string n; loop rest
    | "--retro-pct" :: n :: rest -> retro_pct := int_of_string n; loop rest
    | "--seed" :: n :: rest -> seed := int_of_string n; loop rest
    | "--token" :: t :: rest -> token := Some t; loop rest
    | "--json" :: rest -> json_out := true; loop rest
    | bad :: _ -> Printf.eprintf "unknown arg: %s\n%!" bad; usage ()
  in
  loop (List.tl (Array.to_list Sys.argv));
  (!nodes, !events, !batch_size, !workers, !dup_pct, !retro_pct, !seed, !token, !json_out)

let frame_to_json (f : Graph_player.playback_frame) =
  JObject
    [
      ("label", JString f.label);
      ("known_at", JInt f.known_at);
      ("valid_at", JInt f.valid_at);
      ("rows", JInt (Int64.of_int f.row_count));
      ("exposed_services", JArray (List.map (fun s -> JString s) f.exposed_services));
      ("changed_refs", JInt (Int64.of_int f.changed_refs));
      ("retracted_refs", JInt (Int64.of_int f.retracted_refs));
      ("canonical_hash", JString f.canonical_hash);
    ]

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let nodes, events, batch_size, workers, dup_pct, retro_pct, seed, token, json_out = parse_args () in
  let endpoints = Array.of_list (List.map Bench_http.parse_endpoint nodes) in
  let lm = Supply_chain.run_scenario_story ?token ~endpoints () in
  let ingest =
    Supply_chain.run_firehose ?token ~endpoints ~events ~batch_size ~workers ~dup_pct ~retro_pct
      ~seed ()
  in
  let frames = Graph_player.verify_story_playback ?token ~endpoints lm in
  let replay = Graph_player.play_log_forward ?token ~endpoints () in
  let parity = Graph_player.verify_parity ?token ~endpoints () in
  if not parity.all_match then failwith "cluster BLAKE2B-256 parity mismatch!";
  if json_out then
    let out =
      JObject
        [
          ( "ingest",
            JObject
              [
                ("events_sent", JInt (Int64.of_int ingest.total_events_sent));
                ("unique_events", JInt (Int64.of_int ingest.unique_events));
                ("committed", JInt (Int64.of_int ingest.committed));
                ("deduplicated", JInt (Int64.of_int ingest.deduplicated));
                ("retries_503", JInt (Int64.of_int ingest.retries_503));
                ("batches", JInt (Int64.of_int ingest.batches));
                ("elapsed_s", JFloat ingest.elapsed_s);
                ("events_per_sec", JFloat ingest.events_per_sec);
                ("batch_p50_ms", JFloat ingest.batch_p50_ms);
                ("batch_p95_ms", JFloat ingest.batch_p95_ms);
                ("batch_p99_ms", JFloat ingest.batch_p99_ms);
                ("final_lsn", JInt ingest.final_lsn);
              ] );
          ( "forward_replay",
            JObject
              [
                ("frames_replayed", JInt (Int64.of_int replay.frames_replayed));
                ("elapsed_s", JFloat replay.replay_elapsed_s);
                ("frames_per_sec", JFloat replay.frames_per_sec);
                ("live_entities", JInt (Int64.of_int replay.live_entities));
                ("graph_edges", JInt (Int64.of_int replay.graph_edges));
                ("affected_services_latest", JInt (Int64.of_int replay.affected_services_latest));
              ] );
          ("playback", JArray (List.map frame_to_json frames));
          ( "parity",
            JObject
              [
                ("nodes_checked", JInt (Int64.of_int parity.nodes_checked));
                ("all_match", JBool parity.all_match);
                ("records", JInt (Int64.of_int parity.records));
                ("last_lsn", JInt parity.last_lsn);
                ("blake2b_256", JString parity.blake2b_256);
              ] );
        ]
    in
    Printf.printf "%s\n%!" (json_to_string out)
  else (
    Printf.printf "=== Recollect Kafka-Throughput & Playable Temporal Graph Benchmark ===\n";
    Printf.printf "Target: %d node(s) | batch_size=%d | workers=%d | dup=%d%% | retro=%d%%\n\n"
      (Array.length endpoints) batch_size workers dup_pct retro_pct;
    Printf.printf "[1] Kafka-Style Batched Ingest Firehose\n";
    Printf.printf "    events_sent=%d (unique=%d, dedup=%d) | committed=%d | 503_retries=%d\n"
      ingest.total_events_sent ingest.unique_events ingest.deduplicated ingest.committed
      ingest.retries_503;
    Printf.printf "    throughput=%.1f events/s (%.2fs across %d batches) | batch p50=%.1fms p95=%.1fms p99=%.1fms\n\n"
      ingest.events_per_sec ingest.elapsed_s ingest.batches ingest.batch_p50_ms ingest.batch_p95_ms
      ingest.batch_p99_ms;
    Printf.printf "[2] Forward Log-to-Graph Replay (/v1/replay)\n";
    Printf.printf "    replayed=%d frames in %.2fs (%.1f frames/s) -> %d live entities, %d typed edges, %d exposed services\n\n"
      replay.frames_replayed replay.replay_elapsed_s replay.frames_per_sec replay.live_entities
      replay.graph_edges replay.affected_services_latest;
    Printf.printf "[3] Bitemporal Graph Time-Travel Playback (/v1/reconstruct + /v1/graph)\n";
    List.iter
      (fun (f : Graph_player.playback_frame) ->
        Printf.printf "    %-40s known=%-4Ld valid=%-5Ld rows=%-3d exposed=[%s] changed=%d retracted=%d hash=%s\n"
          f.label f.known_at f.valid_at f.row_count (String.concat "," f.exposed_services)
          f.changed_refs f.retracted_refs
          (String.sub f.canonical_hash 0 (min 12 (String.length f.canonical_hash))))
      frames;
    Printf.printf "\n[4] Cluster Parity (/v1/verify)\n";
    Printf.printf "    %d/%d nodes match | records=%d last_lsn=%Ld blake2b=%s\n%!"
      parity.nodes_checked parity.nodes_checked parity.records parity.last_lsn
      (String.sub parity.blake2b_256 0 (min 16 (String.length parity.blake2b_256))))
