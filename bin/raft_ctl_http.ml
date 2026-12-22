(* HTTP client, observability renderers, and control operations for recollect_raft. *)

open Recollect
open Http_json

type node = { id : int; host : string; http_port : int; raft_port : int }

let fail msg =
  Printf.eprintf "recollect_raft: %s\n%!" msg;
  exit 1

let parse_node s =
  try
    let at = String.index s '@' and col = String.rindex s ':' in
    let id = int_of_string (String.sub s 0 at)
    and host = String.sub s (at + 1) (col - at - 1)
    and http_port = int_of_string (String.sub s (col + 1) (String.length s - col - 1)) in
    if id <= 0 || host = "" || http_port < 1 || http_port > 65535 then raise Exit;
    { id; host; http_port; raft_port = 0 }
  with _ -> fail ("invalid node spec (want id@host:port): " ^ s)

let parse_nodes_csv s =
  String.split_on_char ',' s |> List.filter (fun x -> String.trim x <> "") |> List.map parse_node

let nodes_csv nodes =
  String.concat "," (List.map (fun n -> Printf.sprintf "%d@%s:%d" n.id n.host n.http_port) nodes)

let http_req ?(timeout = 3.5) n ~meth ~path ?(body = "") () =
  try
    match Unix.getaddrinfo n.host (string_of_int n.http_port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
    | [] -> Error ("cannot resolve " ^ n.host)
    | ai :: _ ->
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
            Unix.setsockopt fd Unix.TCP_NODELAY true;
            Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
            Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
            let rec conn () = try Unix.connect fd ai.ai_addr with Unix.Unix_error (Unix.EINTR, _, _) -> conn () in
            conn ();
            let req = Printf.sprintf
              "%s %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
              meth path n.host n.http_port (String.length body) body in
            let rec send off =
              if off < String.length req then
                match Unix.write_substring fd req off (String.length req - off) with
                | k -> send (off + k) | exception Unix.Unix_error (Unix.EINTR, _, _) -> send off
            in
            send 0;
            let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
            let rec recv () =
              match Unix.read fd tmp 0 4096 with
              | 0 -> () | k -> Buffer.add_subbytes buf tmp 0 k; recv ()
              | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
            in
            recv ();
            let raw = Buffer.contents buf in
            let rec find i =
              if i + 3 >= String.length raw then None else if String.sub raw i 4 = "\r\n\r\n" then Some i else find (i + 1)
            in
            match find 0 with
            | None -> Error "truncated HTTP response"
            | Some idx -> (
                let hdr = String.sub raw 0 idx and b = String.sub raw (idx + 4) (String.length raw - idx - 4) in
                let line = List.hd (String.split_on_char '\r' hdr) in
                match String.split_on_char ' ' line with
                | _ :: code :: _ -> (match int_of_string_opt code with Some c -> Ok (c, b) | None -> Error ("bad HTTP status: " ^ line))
                | _ -> Error ("malformed HTTP status: " ^ line)))
  with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s: %s" fn (Unix.error_message e))

let jparse s = match Json_parser.parse s with Ok j -> Some j | Error _ -> None
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jint64 k j = match jfield k j with Some (JInt n) -> Some n | _ -> None
let jbool k j = match jfield k j with Some (JBool b) -> Some b | _ -> None
let jlist k j = match jfield k j with Some (JArray xs) -> xs | _ -> []
let jint k j = Option.map Int64.to_int (jint64 k j)

let format_faults j =
  match jfield "faults" j with
  | None -> "-"
  | Some fj ->
      let parts = ref [] in
      if jbool "paused" fj = Some true then parts := "paused" :: !parts;
      (match jint "drop_pct" fj with Some d when d > 0 -> parts := Printf.sprintf "drop=%d%%" d :: !parts | _ -> ());
      (match jint "dup_pct" fj with Some d when d > 0 -> parts := Printf.sprintf "dup=%d%%" d :: !parts | _ -> ());
      (match jint "delay_ms" fj with Some d when d > 0 -> parts := Printf.sprintf "delay=%dms" d :: !parts | _ -> ());
      let blk = jlist "blocked_peers" fj |> List.filter_map (function JInt x -> Some (Int64.to_string x) | _ -> None) in
      if blk <> [] then parts := Printf.sprintf "blk=[%s]" (String.concat "," blk) :: !parts;
      if !parts = [] then "clean" else String.concat " " (List.rev !parts)

let find_leader nodes =
  let check n =
    match http_req ~timeout:1.5 n ~meth:"GET" ~path:"/v1/raft/status" () with
    | Ok (200, b) -> Option.map (fun j -> (n, jstr "role" j, jint "leader" j)) (jparse b)
    | _ -> None
  in
  let rs = List.filter_map check nodes in
  match List.find_opt (fun (_, role, _) -> role = Some "leader") rs with
  | Some (n, _, _) -> Some n
  | None ->
      List.find_map
        (fun (_, _, lid) -> Option.bind lid (fun id -> List.find_opt (fun n -> n.id = id) nodes))
        rs

let print_status_table ?(label = "Recollect Raft Cluster") nodes =
  let up = ref 0 and ready_cnt = ref 0 and leaders = ref [] in
  let voters_n = ref 0 and learners_n = ref 0 and props_ok = ref 0 and props_err = ref 0 in
  let reads_ok = ref 0 and reads_err = ref 0 and snaps_exp = ref 0 and snaps_inst = ref 0 in
  let fault_api = ref false in
  Printf.printf "%s (%d nodes)\n" label (List.length nodes);
  Printf.printf "%-3s %-10s %-6s %-5s %-7s %-7s %-11s %-6s %-6s %-6s %s\n"
    "ID" "ROLE" "LEADER" "TERM" "COMMIT" "APPLIED" "WAL" "LSN" "RECS" "READY" "FAULTS";
  Printf.printf "%s\n" (String.make 88 '-');
  List.iter
    (fun n ->
      match http_req ~timeout:1.5 n ~meth:"GET" ~path:"/v1/raft/status" () with
      | Ok (200, b) -> (
          match jparse b with
          | None -> Printf.printf "%-3d %-10s (invalid JSON)\n" n.id "error"
          | Some j ->
              incr up;
              let role = Option.value (jstr "role" j) ~default:"?" in
              let lid = match jint "leader" j with Some i -> string_of_int i | None -> "-" in
              let term = Option.value (jint64 "term" j) ~default:0L in
              let commit = Option.value (jint64 "commit" j) ~default:0L in
              let applied = Option.value (jint64 "applied" j) ~default:0L in
              let wf = Option.value (jint64 "wal_first_index" j) ~default:0L in
              let wl = Option.value (jint64 "wal_last_index" j) ~default:0L in
              let lsn = Option.value (jint64 "committed_lsn" j) ~default:0L in
              let recs = Option.value (jint "record_count" j) ~default:0 in
              let rdy =
                match http_req ~timeout:3.0 n ~meth:"GET" ~path:"/ready" () with
                | Ok (200, _) -> incr ready_cnt; "YES"
                | Ok (c, _) -> Printf.sprintf "NO(%d)" c
                | Error _ -> "TIMEOUT"
              in
              if role = "leader" then leaders := Printf.sprintf "%d(t%Ld)" n.id term :: !leaders;
              voters_n := max !voters_n (List.length (jlist "voters" j));
              learners_n := max !learners_n (List.length (jlist "learners" j));
              props_ok := !props_ok + Option.value (jint "proposals_ok" j) ~default:0;
              props_err := !props_err + Option.value (jint "proposals_failed" j) ~default:0;
              reads_ok := !reads_ok + Option.value (jint "reads_ok" j) ~default:0;
              reads_err := !reads_err + Option.value (jint "reads_failed" j) ~default:0;
              snaps_exp := !snaps_exp + Option.value (jint "snapshots_exported" j) ~default:0;
              snaps_inst := !snaps_inst + Option.value (jint "snapshots_installed" j) ~default:0;
              if jbool "fault_api_enabled" j = Some true then fault_api := true;
              Printf.printf "%-3d %-10s %-6s %-5Ld %-7Ld %-7Ld %-11s %-6Ld %-6d %-6s %s\n"
                n.id role lid term commit applied (Printf.sprintf "%Ld..%Ld" wf wl)
                lsn recs rdy (format_faults j))
      | Ok (c, _) -> Printf.printf "%-3d %-10s HTTP %d\n" n.id "error" c
      | Error _ -> Printf.printf "%-3d %-10s %-6s %-5s %-7s %-7s %-11s %-6s %-6s %-6s %s\n"
                     n.id "DOWN" "-" "-" "-" "-" "-" "-" "-" "NO" "unreachable")
    nodes;
  let ldr_s = if !leaders = [] then "none" else String.concat "," (List.rev !leaders) in
  Printf.printf
    "\nSummary: %d/%d up | %d/%d ready | leader=%s | voters=%d learners=%d | fault-api=%s\n"
    !up (List.length nodes) !ready_cnt (List.length nodes) ldr_s !voters_n !learners_n
    (if !fault_api then "enabled" else "disabled");
  Printf.printf "Totals : proposals=%dok/%derr | read-barriers=%dok/%derr | snapshots=%dexp/%dinst\n%!"
    !props_ok !props_err !reads_ok !reads_err !snaps_exp !snaps_inst

let cmd_watch ?label ~interval_s nodes =
  let stop = ref false in
  Sys.set_signal Sys.sigint (Sys.Signal_handle (fun _ -> stop := true));
  while not !stop do
    let tm = Unix.localtime (Unix.time ()) in
    Printf.printf "\027[H\027[2J[%02d:%02d:%02d] Ctrl-C to stop watching\n"
      tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec;
    print_status_table ?label nodes;
    Unix.sleepf interval_s
  done

let cmd_verify nodes =
  let expected = ref None and ok_all = ref true in
  Printf.printf "%-3s %-7s %-8s %-8s %s\n" "ID" "STATUS" "RECORDS" "LSN" "BLAKE2B-256";
  Printf.printf "%s\n" (String.make 78 '-');
  List.iter
    (fun n ->
      match http_req ~timeout:4.0 n ~meth:"GET" ~path:"/v1/verify" () with
      | Ok (200, b) -> (
          match jparse b with
          | Some j when jbool "ok" j = Some true ->
              let recs = Option.value (jint64 "records" j) ~default:0L
              and lsn = Option.value (jint64 "last_lsn" j) ~default:0L
              and dig = Option.value (jstr "blake2b_256" j) ~default:"" in
              let tuple = (recs, lsn, dig) in
              (match !expected with
              | None -> expected := Some tuple
              | Some exp when exp <> tuple -> ok_all := false
              | Some _ -> ());
              Printf.printf "%-3d %-7s %-8Ld %-8Ld %s\n" n.id "OK" recs lsn dig
          | _ -> ok_all := false; Printf.printf "%-3d %-7s %s\n" n.id "BAD" b)
      | Ok (c, b) -> ok_all := false; Printf.printf "%-3d HTTP%d %s\n" n.id c b
      | Error e -> ok_all := false; Printf.printf "%-3d DOWN    %s\n" n.id e)
    nodes;
  if !ok_all && !expected <> None then
    Printf.printf "\nPASS: %d/%d nodes have identical BLAKE2B-256 digests.\n%!" (List.length nodes) (List.length nodes)
  else fail "cluster /v1/verify parity check failed"

let cmd_metrics nodes node_opt =
  let targets =
    match node_opt with
    | None -> nodes
    | Some id -> (
        match List.find_opt (fun n -> n.id = id) nodes with
        | Some n -> [ n ]
        | None -> fail (Printf.sprintf "node %d not found" id))
  in
  List.iter
    (fun n ->
      Printf.printf "=== node %d (%s:%d) /metrics ===\n" n.id n.host n.http_port;
      match http_req ~timeout:2.0 n ~meth:"GET" ~path:"/metrics" () with
      | Ok (200, b) -> print_string b; flush stdout
      | Ok (c, b) -> Printf.printf "HTTP %d: %s\n%!" c b
      | Error e -> Printf.printf "ERROR: %s\n%!" e)
    targets

let pick_node nodes node_opt =
  match node_opt with
  | Some id -> (
      match List.find_opt (fun n -> n.id = id) nodes with
      | Some n -> n
      | None -> fail (Printf.sprintf "node %d not in cluster" id))
  | None -> ( match nodes with n :: _ -> n | [] -> fail "empty node list")

let cmd_write nodes ~node_opt ~key ~payload ~req_id ~entity_type =
  let target = pick_node nodes node_opt in
  let rid = match req_id with
    | Some r when r <> "" -> r
    | _ -> Printf.sprintf "ctl-%Ld-%04x" (Int64.of_float (Unix.gettimeofday () *. 1000.0)) (Random.int 0xffff)
  in
  let body = json_to_string (JObject [
    ("request_id", JString rid); ("schema", JString "uf.ctl:manual@1"); ("author", JString "cli:recollect_raft");
    ("entity_type", JString entity_type); ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload) ])
  in
  let t0 = Unix.gettimeofday () in
  match http_req ~timeout:5.0 target ~meth:"POST" ~path:"/v1/append" ~body () with
  | Ok (code, resp) ->
      Printf.printf "POST /v1/append -> node %d (HTTP %d, %.1fms)\n%s\n%!" target.id code ((Unix.gettimeofday () -. t0) *. 1000.0) resp;
      if code <> 200 then exit 1
  | Error e -> fail ("write failed: " ^ e)

let cmd_read nodes ~node_opt ~key ~entity_type ~stale =
  let target = pick_node nodes node_opt in
  let path =
    Printf.sprintf "/v1/entity?type=%s&key=%s%s" entity_type key (if stale then "&stale=true" else "")
  in
  let t0 = Unix.gettimeofday () in
  match http_req ~timeout:4.0 target ~meth:"GET" ~path () with
  | Ok (code, resp) ->
      let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
      Printf.printf "GET %s -> node %d (HTTP %d, %.1fms)\n%s\n%!" path target.id code ms resp;
      if code <> 200 then exit 1
  | Error e -> fail ("read failed: " ^ e)

let cmd_transfer nodes ~target_id =
  let leader = match find_leader nodes with Some n -> n | None -> fail "no elected leader found" in
  let body = Printf.sprintf {|{"target_id":%d}|} target_id in
  match http_req ~timeout:4.0 leader ~meth:"POST" ~path:"/v1/raft/transfer-leader" ~body () with
  | Ok (200, resp) -> Printf.printf "Transfer requested on leader %d -> %d: %s\n%!" leader.id target_id resp
  | Ok (c, resp) -> fail (Printf.sprintf "transfer HTTP %d: %s" c resp)
  | Error e -> fail ("transfer failed: " ^ e)

let cmd_snapshot nodes ~node_opt =
  let target =
    match node_opt with
    | Some _ -> pick_node nodes node_opt
    | None -> ( match find_leader nodes with Some l -> l | None -> pick_node nodes None)
  in
  match http_req ~timeout:5.0 target ~meth:"POST" ~path:"/v1/raft/snapshot" ~body:"{}" () with
  | Ok (200, resp) -> Printf.printf "Snapshot on node %d: %s\n%!" target.id resp
  | Ok (c, resp) -> fail (Printf.sprintf "snapshot HTTP %d: %s" c resp)
  | Error e -> fail ("snapshot failed: " ^ e)

let post_fault n body =
  match http_req ~timeout:3.0 n ~meth:"POST" ~path:"/v1/raft/faults" ~body () with
  | Ok (200, resp) -> Printf.printf "node %d faults -> %s\n%!" n.id resp
  | Ok (403, _) -> fail (Printf.sprintf "node %d returned 403 (restart cluster with --fault-api)" n.id)
  | Ok (c, resp) -> fail (Printf.sprintf "node %d faults HTTP %d: %s" n.id c resp)
  | Error e -> fail (Printf.sprintf "node %d faults error: %s" n.id e)

let cmd_partition nodes ~side_a ~side_b =
  let block_json ids =
    json_to_string (JObject [ ("blocked_peers", JArray (List.map (fun id -> JInt (Int64.of_int id)) ids)) ])
  in
  List.iter
    (fun n ->
      if List.mem n.id side_a then post_fault n (block_json side_b)
      else if List.mem n.id side_b then post_fault n (block_json side_a))
    nodes

let cmd_heal nodes = List.iter (fun n -> post_fault n {|{"reset":true}|}) nodes
