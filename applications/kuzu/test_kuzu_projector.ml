(* End-to-end test for Recollect -> KuzuDB temporal graph export:
   launches live recollectd, appends a bitemporal supply-chain DAG with
   retroactive CVE, stale pinned revision (Changed), and retracted false
   positive (Retracted), invokes recollect_kuzu at T1/T2/T3, and verifies
   generated node/rel/observation CSVs, load.cypher DDL/COPY, and manifest.json. *)

open Recollect
open Http_json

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

let http_req ~port ~meth ~path ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let req =
      Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
        meth path port (String.length body) body
    in
    ignore (Unix.write_substring fd req 0 (String.length req));
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec loop () = match Unix.read fd tmp 0 4096 with 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; loop () in
    loop ();
    let raw = Buffer.contents buf in
    let rec sep i = if String.sub raw i 4 = "\r\n\r\n" then i else sep (i + 1) in
    let i = sep 0 in
    let code = int_of_string (List.nth (String.split_on_char ' ' (List.hd (String.split_on_char '\r' (String.sub raw 0 i)))) 1) in
    (code, String.sub raw (i + 4) (String.length raw - i - 4)))

let post_ev ~port json =
  let c, b = http_req ~port ~meth:"POST" ~path:"/v1/append" ~body:(json_to_string json) () in
  check (Printf.sprintf "append HTTP %d: %s" c b) (c = 200);
  match Json_parser.parse b with
  | Ok (JObject fs) -> (match List.assoc_opt "lsn" fs with Some (JInt n) -> n | _ -> 0L)
  | _ -> failwith "bad append response"

let find_bin cands = List.find Sys.file_exists cands

let () =
  let dir = mk_tmp "recollect_kuzu_test" in
  let port = free_port () in
  let recollectd = find_bin [ "../../bin/recollectd.exe"; "_build/default/bin/recollectd.exe" ] in
  let kuzu_exe = find_bin [ "./recollect_kuzu.exe"; "_build/default/applications/kuzu/recollect_kuzu.exe" ] in
  let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
  let pid =
    Unix.create_process recollectd
      [| recollectd; "--host"; "127.0.0.1"; "--port"; string_of_int port; "--dir"; Filename.concat dir "store"; "--stream"; "sc" |]
      dn dn dn
  in
  Unix.close dn;
  Fun.protect
    ~finally:(fun () -> (try Unix.kill pid Sys.sigkill with _ -> ()); Unix.sleepf 0.1; rm_rf dir)
    (fun () ->
      let rec wait n =
        if (try fst (http_req ~port ~meth:"GET" ~path:"/health" ()) = 200 with _ -> false) then ()
        else if n = 0 then failwith "recollectd /health timeout"
        else (Unix.sleepf 0.05; wait (n - 1))
      in
      wait 60;
      let ev ~rid ~et ~key ~vf ?(kind = "live") ?retract_lsn ?(refs = []) payload =
        let fs =
          [ ("request_id", JString rid); ("schema", JString "sc:v1@1"); ("author", JString "test");
            ("entity_type", JString et); ("key", JString key); ("valid_from_ms", JInt vf);
            ("kind", JString kind); ("payload", JString payload); ("refs", JArray refs) ]
        in
        let fs = match retract_lsn with Some l -> fs @ [ ("retract_lsn", JInt l) ] | None -> fs in
        post_ev ~port (JObject fs)
      in
      let ref_ ~ek ~tt ~tk ?tr () =
        let b = [ ("edge_kind", JString ek); ("target_type", JString tt); ("target_key", JString tk) ] in
        JObject (match tr with Some r -> b @ [ ("target_rev", JInt r) ] | None -> b)
      in
      ignore (ev ~rid:"k1" ~et:"package" ~key:"pkg-tls" ~vf:1000L {|{"v":"1.0"}|});
      ignore (ev ~rid:"k2" ~et:"package" ~key:"pkg-http" ~vf:1000L
        ~refs:[ ref_ ~ek:"depends_on" ~tt:"package" ~tk:"pkg-tls" ~tr:1L () ] {|{"v":"2.0"}|});
      let t1 = ev ~rid:"k3" ~et:"service" ~key:"svc-pay" ~vf:1000L
        ~refs:[ ref_ ~ek:"depends_on" ~tt:"package" ~tk:"pkg-http" ~tr:1L () ] {|{"owner":"pay,core"}|} in
      ignore (ev ~rid:"k4" ~et:"advisory" ~key:"cve-1" ~vf:1200L
        ~refs:[ ref_ ~ek:"affects" ~tt:"package" ~tk:"pkg-tls" () ] {|{"sev":"crit"}|});
      let fp_lsn = ev ~rid:"k5" ~et:"advisory" ~key:"cve-fp" ~vf:1200L
        ~refs:[ ref_ ~ek:"affects" ~tt:"package" ~tk:"pkg-http" () ] {|{"sev":"high"}|} in
      ignore (ev ~rid:"k6" ~et:"claim" ~key:"ticket-1" ~vf:1300L
        ~refs:[ ref_ ~ek:"cites" ~tt:"advisory" ~tk:"cve-fp" () ] {|{"note":"check"}|});
      let t2 = ev ~rid:"k7" ~et:"package" ~key:"pkg-tls" ~vf:2000L {|{"v":"1.1"}|} in
      let t3 = ev ~rid:"k8" ~et:"advisory" ~key:"cve-fp" ~vf:1200L ~kind:"retract" ~retract_lsn:fp_lsn {|{"r":"fp"}|} in
      let run_export name known valid =
        let out = Filename.concat dir name in
        let cmd =
          Printf.sprintf "%s --url http://127.0.0.1:%d --out-dir %s --known-at %Ld --valid-at %Ld >/dev/null"
            (Filename.quote kuzu_exe) port (Filename.quote out) known valid
        in
        check ("recollect_kuzu " ^ name) (Sys.command cmd = 0);
        out
      in
      let d1 = run_export "t1" t1 1500L in
      let d2 = run_export "t2" t2 2500L in
      let d3 = run_export "t3" t3 1500L in
      let read f = In_channel.with_open_bin f In_channel.input_all in
      let cyp1 = read (Filename.concat d1 "load.cypher") in
      check "T1 multi-pair depends_on DDL" (contains ~needle:"FROM service TO package" cyp1 && contains ~needle:"FROM package TO package" cyp1);
      check "T1 CSV quotes comma payload" (contains ~needle:"\"{\"\"owner\"\":\"\"pay,core\"\"}\"" (read (Filename.concat d1 "nodes_service.csv")));
      let cyp2 = read (Filename.concat d2 "load.cypher") in
      check "T2 includes affects rel" (contains ~needle:"CREATE REL TABLE IF NOT EXISTS affects" cyp2);
      check "T2 observations flag changed" (contains ~needle:",changed," (read (Filename.concat d2 "observations.csv")));
      check "T3 observations flag retracted" (contains ~needle:",retracted," (read (Filename.concat d3 "observations.csv")));
      check "T3 manifest has canonical_hash" (contains ~needle:"\"canonical_hash\"" (read (Filename.concat d3 "manifest.json")));
      Printf.printf "PASS: KuzuDB temporal graph export verified across T1/T2/T3 (multi-pair rels, CSV quoting, Changed & Retracted observations)\n%!")
