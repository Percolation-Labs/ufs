(* CLI runner for zero-projection iterated agent graph walks over live recollectd HTTP. *)

open Recollect_walk_lib

let env_token () =
  let get k = match Sys.getenv_opt k with Some v when String.trim v <> "" -> Some v | _ -> None in
  match get "RECOLLECT_TOKEN" with
  | Some _ as t -> t
  | None -> (match get "UF_RECOLLECT_TOKEN" with Some _ as t -> t | None -> get "UF_TOKEN")

let () =
  let url = ref "http://127.0.0.1:7420" in
  let demo = ref false in
  let probe = ref "checkout" in
  let known_at = ref 0L in
  let valid_at = ref 2500L in
  let budget = ref 10 in
  let specs =
    [
      ("--url", Arg.Set_string url, "Recollect HTTP URL (default http://127.0.0.1:7420)");
      ("--demo", Arg.Set demo, "Seed scenario and run all 4 iterated-walk demonstrations");
      ("--probe", Arg.Set_string probe, "Keyword probe for /v1/index?q=...");
      ("--known-at", Arg.String (fun s -> known_at := Int64.of_string s), "Knowledge cutoff LSN");
      ("--valid-at", Arg.String (fun s -> valid_at := Int64.of_string s), "Valid-time timestamp ms");
      ("--budget", Arg.Set_int budget, "Maximum graph expansions (default 10)");
    ]
  in
  Arg.parse specs (fun _ -> ()) "recollect_walk [--url URL] [--demo | --probe Q --known-at LSN --valid-at MS --budget N]";
  let token = env_token () in
  if !demo then (
    let lm = Walk_scenario.seed ?token ~url:!url () in
    Printf.printf "Seeded change-control scenario: T1=%Ld T2=%Ld T3=%Ld\n\n%!"
      lm.t1_release_lsn lm.t2_crisis_lsn lm.t3_retracted_lsn;
    let r1 =
      Iter_walker.investigate_incident ?token ~url:!url ~probe_query:"checkout latency"
        ~known_at:lm.t3_retracted_lsn ~valid_at:2500L ~budget:10 ()
    in
    Iter_walker.print_report r1;
    print_newline ();
    let r2 =
      Iter_walker.investigate_incident ?token ~url:!url ~probe_query:"checkout"
        ~known_at:lm.t1_release_lsn ~valid_at:1500L ~budget:10 ()
    in
    Iter_walker.print_report r2;
    print_newline ();
    let r3 =
      Iter_walker.investigate_incident ?token ~url:!url ~probe_query:"checkout"
        ~known_at:lm.t2_crisis_lsn ~valid_at:1500L ~budget:10 ()
    in
    Iter_walker.print_report r3;
    print_newline ();
    let r4 =
      Iter_walker.investigate_incident ?token ~url:!url ~probe_query:"checkout latency"
        ~known_at:lm.t3_retracted_lsn ~valid_at:2500L ~budget:2 ()
    in
    Iter_walker.print_report r4)
  else
    let k =
      if !known_at > 0L then !known_at
      else
        match Walk_scenario.get_json ?token ~url:!url ~path:"/health" () with
        | Ok (200, j) -> Option.value (Walk_scenario.jint "committed_lsn" j) ~default:Int64.max_int
        | _ -> Int64.max_int
    in
    let r =
      Iter_walker.investigate_incident ?token ~url:!url ~probe_query:!probe
        ~known_at:k ~valid_at:!valid_at ~budget:!budget ()
    in
    Iter_walker.print_report r
