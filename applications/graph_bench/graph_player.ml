(* Forward log-to-graph player and bitemporal playback verifier.
   Tails committed frames via GET /v1/replay to construct an evolving adjacency
   graph, then queries GET /v1/reconstruct and GET /v1/graph at T1/T2/T3/latest
   to verify blast-radius reachability, Changed/Retracted ref observations, and
   multi-node BLAKE2B-256 parity. *)

open Recollect
open Http_json

type replay_graph_stats = {
  frames_replayed : int;
  replay_elapsed_s : float;
  frames_per_sec : float;
  live_entities : int;
  graph_edges : int;
  affected_services_latest : int;
}

type playback_frame = {
  label : string;
  known_at : int64;
  valid_at : int64;
  row_count : int;
  exposed_services : string list;
  changed_refs : int;
  retracted_refs : int;
  canonical_hash : string;
}

type parity_result = {
  nodes_checked : int;
  all_match : bool;
  records : int;
  last_lsn : int64;
  blake2b_256 : string;
}

let get_json ?token ~endpoints ~path () =
  match Bench_http.call_retry ?token ~endpoints ~meth:"GET" ~path () with
  | Error e -> failwith ("GET " ^ path ^ " failed: " ^ e)
  | Ok (200, body, _) -> (
      match Bench_http.jparse body with
      | Ok j -> j
      | Error e -> failwith ("bad JSON from " ^ path ^ ": " ^ e))
  | Ok (c, body, _) -> failwith (Printf.sprintf "GET %s HTTP %d: %s" path c body)

let parse_ref_edge = function
  | JObject fs -> (
      match (Bench_http.jstr "edge_kind" (JObject fs), Bench_http.jstr "target_type" (JObject fs), Bench_http.jstr "target_key" (JObject fs)) with
      | Some ek, Some tt, Some tk -> Some (ek, tt, tk)
      | _ -> None)
  | _ -> None

let compute_blast_radius ~rows =
  let deps : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let rev_deps : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let direct_vuln : (string, unit) Hashtbl.t = Hashtbl.create 32 in
  let services : (string, unit) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (et, k, refs) ->
      let node = et ^ ":" ^ k in
      if et = "service" then Hashtbl.replace services k ();
      List.iter
        (fun (ek, tt, tk) ->
          let dst = tt ^ ":" ^ tk in
          if ek = "depends_on" then (
            Hashtbl.replace deps node (dst :: Option.value (Hashtbl.find_opt deps node) ~default:[]);
            Hashtbl.replace rev_deps dst (node :: Option.value (Hashtbl.find_opt rev_deps dst) ~default:[]))
          else if ek = "affects" && et = "advisory" then Hashtbl.replace direct_vuln dst ())
        refs)
    rows;
  let visited : (string, unit) Hashtbl.t = Hashtbl.create 64 in
  let q = Queue.create () in
  Hashtbl.iter (fun n () -> Hashtbl.replace visited n (); Queue.push n q) direct_vuln;
  while not (Queue.is_empty q) do
    let cur = Queue.pop q in
    List.iter
      (fun parent ->
        if not (Hashtbl.mem visited parent) then (
          Hashtbl.replace visited parent ();
          Queue.push parent q))
      (Option.value (Hashtbl.find_opt rev_deps cur) ~default:[])
  done;
  Hashtbl.fold
    (fun svc () acc -> if Hashtbl.mem visited ("service:" ^ svc) then svc :: acc else acc)
    services []
  |> List.sort String.compare

let play_log_forward ?token ~endpoints ?(page_size = 500) () : replay_graph_stats =
  let t0 = Unix.gettimeofday () in
  let state : (string * string, (string * string * string) list) Hashtbl.t = Hashtbl.create 256 in
  let total_frames = ref 0 in
  let rec loop after_lsn =
    let path = Printf.sprintf "/v1/replay?after_lsn=%Ld&limit=%d" after_lsn page_size in
    let j = get_json ?token ~endpoints ~path () in
    let frames = Option.value (Bench_http.jlist "frames" j) ~default:[] in
    let max_lsn = ref after_lsn in
    List.iter
      (fun f ->
        incr total_frames;
        let lsn = Option.value (Bench_http.jint "lsn" f) ~default:!max_lsn in
        if lsn > !max_lsn then max_lsn := lsn;
        let et = Option.value (Bench_http.jstr "entity_type" f) ~default:"" in
        let key = Option.value (Bench_http.jstr "key" f) ~default:"" in
        let kind = Option.value (Bench_http.jstr "kind" f) ~default:"live" in
        if kind = "tombstone" || kind = "retract" then Hashtbl.remove state (et, key)
        else
          let refs =
            Option.value (Bench_http.jlist "refs" f) ~default:[] |> List.filter_map parse_ref_edge
          in
          Hashtbl.replace state (et, key) refs)
      frames;
    if List.length frames >= page_size && !max_lsn > after_lsn then loop !max_lsn
  in
  loop 0L;
  let elapsed = max 0.001 (Unix.gettimeofday () -. t0) in
  let rows = Hashtbl.fold (fun (et, k) refs acc -> (et, k, refs) :: acc) state [] in
  let edge_count = List.fold_left (fun acc (_, _, r) -> acc + List.length r) 0 rows in
  let affected = compute_blast_radius ~rows in
  {
    frames_replayed = !total_frames;
    replay_elapsed_s = elapsed;
    frames_per_sec = float_of_int !total_frames /. elapsed;
    live_entities = List.length rows;
    graph_edges = edge_count;
    affected_services_latest = List.length affected;
  }

let inspect_bitemporal_frame ?token ~endpoints ~label ~known_at ~valid_at () : playback_frame =
  let path = Printf.sprintf "/v1/reconstruct?known_at=%Ld&valid_at=%Ld" known_at valid_at in
  let j = get_json ?token ~endpoints ~path () in
  let raw_rows = Option.value (Bench_http.jlist "rows" j) ~default:[] in
  let rows =
    List.filter_map
      (fun r ->
        match (Bench_http.jstr "entity_type" r, Bench_http.jstr "key" r) with
        | Some et, Some k ->
            let refs =
              Option.value (Bench_http.jlist "refs" r) ~default:[] |> List.filter_map parse_ref_edge
            in
            Some (et, k, refs)
        | _ -> None)
      raw_rows
  in
  let obs = Option.value (Bench_http.jlist "ref_observations" j) ~default:[] in
  let changed = ref 0 and retracted = ref 0 in
  List.iter
    (fun o ->
      match Bench_http.jstr "status" o with
      | Some "changed" -> incr changed
      | Some "retracted" -> incr retracted
      | _ -> ())
    obs;
  {
    label;
    known_at;
    valid_at;
    row_count = List.length rows;
    exposed_services = compute_blast_radius ~rows;
    changed_refs = !changed;
    retracted_refs = !retracted;
    canonical_hash = Option.value (Bench_http.jstr "canonical_hash" j) ~default:"";
  }

let verify_parity ?token ~endpoints () : parity_result =
  let results =
    Array.to_list endpoints
    |> List.map (fun ep ->
           match Bench_http.request ?token ~ep ~meth:"GET" ~path:"/v1/verify" () with
           | Ok (200, b) -> (
               match Bench_http.jparse b with
               | Ok j ->
                   ( Int64.to_int (Option.value (Bench_http.jint "records" j) ~default:0L),
                     Option.value (Bench_http.jint "last_lsn" j) ~default:0L,
                     Option.value (Bench_http.jstr "blake2b_256" j) ~default:"" )
               | Error e -> failwith ("verify json error: " ^ e))
           | Ok (c, b) -> failwith (Printf.sprintf "verify %s HTTP %d: %s" ep.raw c b)
           | Error e -> failwith ("verify " ^ ep.raw ^ " failed: " ^ e))
  in
  match results with
  | [] -> { nodes_checked = 0; all_match = true; records = 0; last_lsn = 0L; blake2b_256 = "" }
  | (r0, l0, h0) :: rest ->
      let all_match = List.for_all (fun (r, l, h) -> r = r0 && l = l0 && h = h0) rest in
      { nodes_checked = List.length results; all_match; records = r0; last_lsn = l0; blake2b_256 = h0 }

let verify_story_playback ?token ~endpoints (lm : Supply_chain.landmarks) =
  let f1 =
    inspect_bitemporal_frame ?token ~endpoints ~label:"T1 release-time (pre-CVE)"
      ~known_at:lm.t1_release_lsn ~valid_at:1500L ()
  in
  let f2 =
    inspect_bitemporal_frame ?token ~endpoints ~label:"T2 retroactive CVE audit @ valid=1500"
      ~known_at:lm.t2_cve_lsn ~valid_at:1500L ()
  in
  let f3 =
    inspect_bitemporal_frame ?token ~endpoints ~label:"T2 post-upgrade pin drift @ valid=2500"
      ~known_at:lm.t2_cve_lsn ~valid_at:2500L ()
  in
  let f4 =
    inspect_bitemporal_frame ?token ~endpoints ~label:"T3 post-retraction cleanup @ valid=1500"
      ~known_at:lm.t3_retracted_lsn ~valid_at:1500L ()
  in
  let g_j =
    get_json ?token ~endpoints
      ~path:(Printf.sprintf "/v1/graph?type=service&key=svc-checkout&known_at=%Ld&valid_at=1500&depth=4" lm.t1_release_lsn)
      ()
  in
  let g_edges = Int64.to_int (Option.value (Bench_http.jint "edge_count" g_j) ~default:0L) in
  if g_edges < 2 then failwith (Printf.sprintf "expected >=2 transitive edges from svc-checkout, got %d" g_edges);
  if f1.exposed_services <> [] then failwith "T1 release-time view should have 0 exposed services";
  let expected_story = [ "svc-billing"; "svc-checkout"; "svc-gateway" ] in
  if not (List.for_all (fun s -> List.mem s f2.exposed_services) expected_story) then
    failwith ("T2 retroactive CVE missing expected exposed services: " ^ String.concat "," f2.exposed_services);
  if f3.changed_refs < 1 then failwith "T2 post-upgrade view should flag >=1 Changed ref observation (pkg-tls rev 1->2)";
  if f4.retracted_refs < 1 then failwith "T3 post-retraction view should flag >=1 Retracted ref observation (audit-ticket-1)";
  [ f1; f2; f3; f4 ]
