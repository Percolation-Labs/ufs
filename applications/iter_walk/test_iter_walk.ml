(* Live end-to-end test: spawns recollectd, seeds the zero-projection
   change-control scenario, and verifies 4 iterated agent walks over HTTP. *)

open Recollect_walk_lib

let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let free_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close s with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt s Unix.SO_REUSEADDR true;
      Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port")

let wait_health url =
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec loop () =
    match Walk_scenario.get_json ~url ~path:"/health" () with
    | Ok (200, _) -> ()
    | _ ->
        if Unix.gettimeofday () > deadline then failwith ("recollectd did not become healthy at " ^ url);
        Unix.sleepf 0.05;
        loop ()
  in
  loop ()

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let () =
  let dir = Filename.temp_file "ufs-iter-walk-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let port = free_port () in
  let url = Printf.sprintf "http://127.0.0.1:%d" port in
  let exe = "../../bin/recollectd.exe" in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
  let pid =
    Unix.create_process exe
      [| exe; "--dir"; dir; "--port"; string_of_int port; "--stream"; "main" |]
      devnull devnull devnull
  in
  Unix.close devnull;
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
      rm_rf dir)
    (fun () ->
      wait_health url;
      let lm = Walk_scenario.seed ~url () in

      (* Walk 1: T3 @ valid=2500 -> prunes retracted cache claim, backtracks to tls-core -> cve-2026-4109 -> adr-021 *)
      let r1 =
        Iter_walker.investigate_incident ~url ~probe_query:"checkout latency"
          ~known_at:lm.t3_retracted_lsn ~valid_at:2500L ~budget:10 ()
      in
      (match r1.verdict with
      | Iter_walker.Complete { witness; retracted_leads; _ } ->
          let keys = List.map (fun (w : Iter_walker.witness_item) -> w.key) witness in
          check (List.mem "inc-404" keys) "Walk 1 witness includes inc-404";
          check (List.mem "cve-2026-4109" keys) "Walk 1 witness includes cve-2026-4109";
          check (List.mem "adr-021" keys) "Walk 1 witness includes superseding governing decision adr-021";
          check (List.exists (fun (n : Iter_walker.node_ref) -> n.key = "clm-cache-regression") retracted_leads)
            "Walk 1 detects and prunes retracted clm-cache-regression";
          check (r1.expansions_used <= 8) "Walk 1 finds answer in bounded expansions"
      | _ -> failwith "Walk 1 expected Complete");

      (* Walk 2: T1 @ valid=1500 -> Friday release view has 0 CVEs (Absent_in_scope, closed search) *)
      let r2 =
        Iter_walker.investigate_incident ~url ~probe_query:"checkout"
          ~known_at:lm.t1_release_lsn ~valid_at:1500L ~budget:10 ()
      in
      (match r2.verdict with
      | Iter_walker.Absent_in_scope { closed_scope; _ } ->
          check (String.length closed_scope > 0) "Walk 2 reports closed_scope";
          check (r2.snapshot_hash <> r1.snapshot_hash) "Walk 2 pinned to distinct T1 snapshot hash"
      | _ -> failwith "Walk 2 at T1 expected Absent_in_scope");

      (* Walk 3: T2 @ valid=1500 -> exact same Friday valid_at now reveals backdated cve-2026-4109 *)
      let r3 =
        Iter_walker.investigate_incident ~url ~probe_query:"checkout"
          ~known_at:lm.t2_crisis_lsn ~valid_at:1500L ~budget:10 ()
      in
      (match r3.verdict with
      | Iter_walker.Complete { witness; _ } ->
          let keys = List.map (fun (w : Iter_walker.witness_item) -> w.key) witness in
          check (List.mem "cve-2026-4109" keys) "Walk 3 T2 retroactive audit discovers backdated cve-2026-4109";
          check (List.mem "adr-014" keys) "Walk 3 @ valid=1500 shows Friday waiver adr-014 was still active then"
      | _ -> failwith "Walk 3 at T2 expected Complete");

      (* Walk 4: Budget exhaustion control -> Incomplete (never fabricates Absent_in_scope) *)
      let r4 =
        Iter_walker.investigate_incident ~url ~probe_query:"checkout latency"
          ~known_at:lm.t3_retracted_lsn ~valid_at:2500L ~budget:2 ()
      in
      (match r4.verdict with
      | Iter_walker.Incomplete { remaining_frontier; _ } ->
          check (remaining_frontier <> []) "Walk 4 reports remaining unexplored frontier"
      | _ -> failwith "Walk 4 with budget=2 expected Incomplete");

      print_endline
        "PASS: live iterated agent walks verified over HTTP (retracted pruning, backtracking, T1/T2/T3 time travel, budget Incomplete, closed Absent_in_scope)")
