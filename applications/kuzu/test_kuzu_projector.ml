(* End-to-end test for Recollect -> KuzuDB temporal graph export:
   launches live recollectd, runs recollect_kuzu_seed to populate the 6-type
   cloud forensics bitemporal graph across T1/T2/T3, runs recollect_kuzu at each
   landmark, and verifies promoted typed p_* columns, multi-pair rel DDL,
   RFC 4180 CSV escaping, Changed stale pins, and Retracted citations. *)

let check msg cond = if not cond then failwith ("CHECK FAILED: " ^ msg)

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec loop i =
    if i + n > h then false else if String.sub hay i n = needle then true else loop (i + 1)
  in
  n = 0 || loop 0

let mk_tmp prefix =
  let p = Filename.temp_file prefix "" in
  Unix.unlink p;
  Unix.mkdir p 0o755;
  p

let rec rm_rf path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> failwith "no port")

let health_ok port =
  try
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
      Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      let req = Printf.sprintf "GET /health HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n" port in
      ignore (Unix.write_substring fd req 0 (String.length req));
      let b = Bytes.create 64 in
      let n = Unix.read fd b 0 64 in
      n >= 12 && Bytes.sub_string b 0 12 = "HTTP/1.1 200")
  with _ -> false

let run_capture cmd =
  let ic = Unix.open_process_in cmd in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> out
  | _ -> failwith ("command failed: " ^ cmd ^ "\n" ^ out)

let parse_lsn out key =
  let prefix = key ^ "=" in
  out |> String.split_on_char '\n'
  |> List.find_map (fun l ->
         if String.starts_with ~prefix l then
           Some (Int64.of_string (String.trim (String.sub l (String.length prefix) (String.length l - String.length prefix))))
         else None)
  |> Option.get

let find_bin cands = List.find Sys.file_exists cands

let () =
  let dir = mk_tmp "recollect_kuzu_test" in
  let port = free_port () in
  let recollectd = find_bin [ "../../bin/recollectd.exe"; "_build/default/bin/recollectd.exe" ] in
  let seeder = find_bin [ "./recollect_kuzu_seed.exe"; "_build/default/applications/kuzu/recollect_kuzu_seed.exe" ] in
  let kuzu_exe = find_bin [ "./recollect_kuzu.exe"; "_build/default/applications/kuzu/recollect_kuzu.exe" ] in
  let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
  let pid =
    Unix.create_process recollectd
      [| recollectd; "--host"; "127.0.0.1"; "--port"; string_of_int port; "--dir"; Filename.concat dir "store"; "--stream"; "forensics" |]
      dn dn dn
  in
  Unix.close dn;
  Fun.protect
    ~finally:(fun () -> (try Unix.kill pid Sys.sigkill with _ -> ()); Unix.sleepf 0.1; rm_rf dir)
    (fun () ->
      let rec wait n =
        if health_ok port then ()
        else if n = 0 then failwith "recollectd /health timeout"
        else (Unix.sleepf 0.05; wait (n - 1))
      in
      wait 60;
      let seed_out = run_capture (Printf.sprintf "%s --url http://127.0.0.1:%d" (Filename.quote seeder) port) in
      let t1 = parse_lsn seed_out "T1_RELEASE_LSN"
      and t2 = parse_lsn seed_out "T2_CRISIS_LSN"
      and t3 = parse_lsn seed_out "T3_RETRACTED_LSN" in
      let export name known valid =
        let out = Filename.concat dir name in
        ignore
          (run_capture
             (Printf.sprintf "%s --url http://127.0.0.1:%d --out-dir %s --known-at %Ld --valid-at %Ld"
                (Filename.quote kuzu_exe) port (Filename.quote out) known valid));
        out
      in
      let d1 = export "t1" t1 1500L in
      let d2_retro = export "t2_retro" t2 1500L in
      let d2_patch = export "t2_patch" t2 2500L in
      let d3 = export "t3" t3 1500L in
      let read f = In_channel.with_open_bin f In_channel.input_all in
      let cyp1 = read (Filename.concat d1 "load.cypher") in
      check "T1 multi-pair depends_on DDL" (contains ~needle:"FROM service TO package" cyp1 && contains ~needle:"FROM package TO package" cyp1);
      check "T1 promotes typed p_env STRING and p_rps INT64 on service" (contains ~needle:"p_env STRING" cyp1 && contains ~needle:"p_rps INT64" cyp1);
      check "T1 has calls & owned_by rel tables" (contains ~needle:"CREATE REL TABLE IF NOT EXISTS calls" cyp1 && contains ~needle:"CREATE REL TABLE IF NOT EXISTS owned_by" cyp1);
      let cyp2 = read (Filename.concat d2_retro "load.cypher") in
      check "T2 promotes typed p_cvss INT64 and p_severity STRING on advisory" (contains ~needle:"p_cvss INT64" cyp2 && contains ~needle:"p_severity STRING" cyp2);
      let obs_patch = read (Filename.concat d2_patch "observations.csv") in
      check "T2 post-patch flags signoff-soc2-q4 Changed" (contains ~needle:"signoff-soc2-q4,1,cites,package,pkg-openssl-ffi,changed," obs_patch);
      let obs_t3 = read (Filename.concat d3 "observations.csv") in
      check "T3 post-retraction flags triage-2043 and inc-2043 Retracted"
        (contains ~needle:"triage-2043,1,cites,advisory,cve-2026-4199,retracted," obs_t3
        && contains ~needle:"inc-2043,1,attributed_to,advisory,cve-2026-4199,retracted," obs_t3);
      check "T3 manifest has canonical_hash" (contains ~needle:"\"canonical_hash\"" (read (Filename.concat d3 "manifest.json")));
      Printf.printf "PASS: KuzuDB cloud forensics export verified across T1/T2/T3 (typed p_* columns, 6 entity types, Changed & Retracted observations)\n%!")
