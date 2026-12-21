(* Real kill -9 process crash & torn-tail recovery test against ../bin/recollectd.exe
   over live loopback TCP HTTP (pure OCaml 5 stdlib + unix). *)

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let check cond msg =
  if not cond then failwith ("ASSERTION FAILED: " ^ msg)

(* --- Minimal self-contained JSON parser for strict response assertions --- *)

type jval =
  | JNull
  | JBool of bool
  | JInt of int64
  | JFloat of float
  | JString of string
  | JArray of jval list
  | JObject of (string * jval) list

let parse_json (s : string) : jval =
  let len = String.length s in
  let pos = ref 0 in
  let skip_ws () =
    while
      !pos < len
      &&
      match s.[!pos] with
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    do
      incr pos
    done
  in
  let expect_char c =
    if !pos >= len || s.[!pos] <> c then
      failwith (Printf.sprintf "JSON parse error: expected %C at %d in %S" c !pos s);
    incr pos
  in
  let parse_string () =
    expect_char '"';
    let buf = Buffer.create 32 in
    let rec loop () =
      if !pos >= len then failwith ("unterminated JSON string in " ^ s);
      let c = s.[!pos] in
      incr pos;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if !pos >= len then failwith "truncated JSON escape";
          let esc = s.[!pos] in
          incr pos;
          (match esc with
          | '"' -> Buffer.add_char buf '"'
          | '\\' -> Buffer.add_char buf '\\'
          | '/' -> Buffer.add_char buf '/'
          | 'b' -> Buffer.add_char buf '\b'
          | 'f' -> Buffer.add_char buf '\x0c'
          | 'n' -> Buffer.add_char buf '\n'
          | 'r' -> Buffer.add_char buf '\r'
          | 't' -> Buffer.add_char buf '\t'
          | 'u' ->
              if !pos + 4 > len then failwith "truncated \\u escape";
              let hex = String.sub s !pos 4 in
              pos := !pos + 4;
              let code = int_of_string ("0x" ^ hex) in
              if code < 128 then Buffer.add_char buf (Char.chr code)
              else Buffer.add_string buf "?"
          | other -> Buffer.add_char buf other);
          loop ()
      | other ->
          Buffer.add_char buf other;
          loop ()
    in
    loop ()
  in
  let parse_number () =
    let start = !pos in
    let is_float = ref false in
    if !pos < len && s.[!pos] = '-' then incr pos;
    while
      !pos < len
      &&
      match s.[!pos] with
      | '0' .. '9' -> true
      | '.' | 'e' | 'E' | '+' | '-' ->
          is_float := true;
          true
      | _ -> false
    do
      incr pos
    done;
    let tok = String.sub s start (!pos - start) in
    if !is_float then JFloat (float_of_string tok)
    else JInt (Int64.of_string tok)
  in
  let rec parse_val () =
    skip_ws ();
    if !pos >= len then failwith ("unexpected EOF in JSON: " ^ s);
    match s.[!pos] with
    | '"' -> JString (parse_string ())
    | '{' ->
        incr pos;
        skip_ws ();
        if !pos < len && s.[!pos] = '}' then (
          incr pos;
          JObject [])
        else
          let rec fields acc =
            skip_ws ();
            let k = parse_string () in
            skip_ws ();
            expect_char ':';
            let v = parse_val () in
            skip_ws ();
            if !pos < len && s.[!pos] = ',' then (
              incr pos;
              fields ((k, v) :: acc))
            else (
              expect_char '}';
              JObject (List.rev ((k, v) :: acc)))
          in
          fields []
    | '[' ->
        incr pos;
        skip_ws ();
        if !pos < len && s.[!pos] = ']' then (
          incr pos;
          JArray [])
        else
          let rec elems acc =
            let v = parse_val () in
            skip_ws ();
            if !pos < len && s.[!pos] = ',' then (
              incr pos;
              elems (v :: acc))
            else (
              expect_char ']';
              JArray (List.rev (v :: acc)))
          in
          elems []
    | 't' ->
        if !pos + 4 <= len && String.sub s !pos 4 = "true" then (
          pos := !pos + 4;
          JBool true)
        else failwith ("invalid literal in JSON: " ^ s)
    | 'f' ->
        if !pos + 5 <= len && String.sub s !pos 5 = "false" then (
          pos := !pos + 5;
          JBool false)
        else failwith ("invalid literal in JSON: " ^ s)
    | 'n' ->
        if !pos + 4 <= len && String.sub s !pos 4 = "null" then (
          pos := !pos + 4;
          JNull)
        else failwith ("invalid literal in JSON: " ^ s)
    | '-' | '0' .. '9' -> parse_number ()
    | c -> failwith (Printf.sprintf "unexpected char %C at %d in JSON: %s" c !pos s)
  in
  parse_val ()

let jfield name = function
  | JObject pairs -> (
      match List.assoc_opt name pairs with
      | Some v -> v
      | None -> failwith ("missing JSON field: " ^ name))
  | _ -> failwith ("expected JSON object when accessing field: " ^ name)

let jstring name j =
  match jfield name j with
  | JString s -> s
  | _ -> failwith ("expected string for JSON field: " ^ name)

let jint64 name j =
  match jfield name j with
  | JInt v -> v
  | _ -> failwith ("expected int for JSON field: " ^ name)

let jbool name j =
  match jfield name j with
  | JBool b -> b
  | _ -> failwith ("expected bool for JSON field: " ^ name)

(* --- Filesystem & process helpers --- *)

let rec rm_rf path =
  try
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
        let dh = Unix.opendir path in
        Fun.protect
          ~finally:(fun () -> try Unix.closedir dh with Unix.Unix_error _ -> ())
          (fun () ->
            let rec loop () =
              match Unix.readdir dh with
              | "." | ".." -> loop ()
              | entry ->
                  rm_rf (Filename.concat path entry);
                  loop ()
              | exception End_of_file -> ()
            in
            loop ());
        Unix.rmdir path
    | _ -> Unix.unlink path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let pid = Unix.getpid () in
  let rec attempt i =
    let dir =
      Filename.concat base
        (Printf.sprintf "%s_%d_%d_%d" prefix pid
           (int_of_float (Unix.gettimeofday () *. 1000.0) land 0xFFFFF)
           i)
    in
    try
      Unix.mkdir dir 0o755;
      dir
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (i + 1)
  in
  attempt 0

let pick_free_port () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | Unix.ADDR_UNIX _ -> 17420 + (Unix.getpid () mod 1000))

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let kill_and_reap pid_ref =
  match !pid_ref with
  | None -> ()
  | Some pid ->
      pid_ref := None;
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      let deadline = Unix.gettimeofday () +. 1.0 in
      let rec poll () =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ ->
            if Unix.gettimeofday () < deadline then (
              Unix.sleepf 0.02;
              poll ())
            else (
              (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
              ignore (waitpid_eintr pid))
        | _, _ -> ()
        | exception Unix.Unix_error (Unix.ECHILD, _, _) -> ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> poll ()
      in
      poll ()

let read_file_best_effort path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  with _ -> ""

(* --- Live TCP HTTP/1.1 client --- *)

let rec write_all_string fd s ofs len =
  if len > 0 then
    match Unix.write_substring fd s ofs len with
    | 0 -> failwith "short zero write on HTTP socket"
    | n -> write_all_string fd s (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all_string fd s ofs len

let find_header_end (s : string) : int option =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r' && s.[i + 3] = '\n' then
      Some i
    else loop (i + 1)
  in
  loop 0

let parse_status_and_content_length (hdr_block : string) : int * int option =
  let lines = String.split_on_char '\n' hdr_block in
  let status =
    match lines with
    | [] -> failwith "empty HTTP response"
    | status_line :: _ -> (
        let trimmed = String.trim status_line in
        match String.split_on_char ' ' trimmed with
        | _proto :: code_s :: _ -> int_of_string code_s
        | _ -> failwith ("malformed HTTP status line: " ^ trimmed))
  in
  let content_len =
    List.find_map
      (fun line ->
        let trimmed = String.trim line in
        match String.index_opt trimmed ':' with
        | None -> None
        | Some idx ->
            let name = String.lowercase_ascii (String.trim (String.sub trimmed 0 idx)) in
            if name = "content-length" then
              let v =
                String.trim (String.sub trimmed (idx + 1) (String.length trimmed - idx - 1))
              in
              int_of_string_opt v
            else None)
      (match lines with [] -> [] | _ :: rest -> rest)
  in
  (status, content_len)

let http_request ~port ~meth ~path ?body () : int * string =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt_float sock Unix.SO_RCVTIMEO 10.0;
      Unix.setsockopt_float sock Unix.SO_SNDTIMEO 10.0;
      Unix.connect sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      let req =
        match body with
        | None ->
            Printf.sprintf
              "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
              meth path port
        | Some b ->
            Printf.sprintf
              "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
              meth path port (String.length b) b
      in
      write_all_string sock req 0 (String.length req);
      let acc = Buffer.create 4096 in
      let chunk = Bytes.create 4096 in
      let header_info = ref None in
      let rec read_loop () =
        let done_reading =
          match !header_info with
          | Some (body_start, Some clen) -> Buffer.length acc >= body_start + clen
          | _ -> false
        in
        if not done_reading then
          match Unix.read sock chunk 0 (Bytes.length chunk) with
          | 0 -> ()
          | n ->
              Buffer.add_subbytes acc chunk 0 n;
              if !header_info = None then (
                let cur = Buffer.contents acc in
                match find_header_end cur with
                | None -> ()
                | Some hend ->
                    let hdr = String.sub cur 0 hend in
                    let _status, clen = parse_status_and_content_length hdr in
                    header_info := Some (hend + 4, clen));
              read_loop ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_loop ()
      in
      read_loop ();
      let raw = Buffer.contents acc in
      match find_header_end raw with
      | None -> failwith ("incomplete HTTP response (no header terminator): " ^ raw)
      | Some hend ->
          let hdr = String.sub raw 0 hend in
          let status, clen = parse_status_and_content_length hdr in
          let body_start = hend + 4 in
          let avail = String.length raw - body_start in
          let resp_body =
            match clen with
            | Some n when n <= avail -> String.sub raw body_start n
            | _ -> String.sub raw body_start avail
          in
          (status, resp_body))

let wait_for_health ~port ~timeout_s : jval =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop last_err =
    if Unix.gettimeofday () > deadline then
      failwith ("recollectd did not become healthy within timeout: " ^ last_err)
    else
      match http_request ~port ~meth:"GET" ~path:"/health" () with
      | 200, body -> parse_json body
      | code, body ->
          Unix.sleepf 0.05;
          loop (Printf.sprintf "HTTP %d: %s" code body)
      | exception exn ->
          Unix.sleepf 0.05;
          loop (Printexc.to_string exn)
  in
  loop "no response yet"

let resolve_daemon_binary () =
  let candidates = [ "../bin/recollectd.exe"; "bin/recollectd.exe" ] in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "cannot locate ../bin/recollectd.exe"

let spawn_daemon ~bin ~dir ~port ~stream ~log_path =
  let log_fd =
    Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644
  in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close log_fd with Unix.Unix_error _ -> ());
      try Unix.close devnull with Unix.Unix_error _ -> ())
    (fun () ->
      let argv =
        [|
          bin;
          "--dir";
          dir;
          "--port";
          string_of_int port;
          "--stream";
          stream;
        |]
      in
      Unix.create_process bin argv devnull log_fd log_fd)

let () =
  Printf.printf "Running real kill -9 process crash & recovery test against recollectd:\n";
  let bin = resolve_daemon_binary () in
  let tmp_dir = make_temp_dir "ufs_kill9_test" in
  let log_path = Filename.concat tmp_dir "recollectd.log" in
  let stream = "uf.crash_test" in
  let child_pid : int option ref = ref None in

  Fun.protect
    ~finally:(fun () ->
      kill_and_reap child_pid;
      rm_rf tmp_dir)
    (fun () ->
      try
        (* Phase 1: Start recollectd on a fresh temp dir and wait for /health *)
        let port1 = pick_free_port () in
        let pid1 = spawn_daemon ~bin ~dir:tmp_dir ~port:port1 ~stream ~log_path in
        child_pid := Some pid1;
        let h0 = wait_for_health ~port:port1 ~timeout_s:5.0 in
        check (jint64 "committed_lsn" h0 = 0L) "initial committed_lsn must be 0";
        Printf.printf "  [1] Started recollectd (pid=%d, port=%d), /health OK\n%!" pid1 port1;

        (* Phase 2: POST /v1/append for req-1, req-2 (with ref), req-3 (retroactive correction) *)
        let req1_body =
          {|{"request_id":"req-1","schema":"test.record@1","author":"test","entity_type":"sensor.temp","key":"4","payload":"42C","commit_ts_ms":901,"valid_from_ms":900,"valid_to_ms":null,"refs":[]}|}
        in
        let req2_body =
          {|{"request_id":"req-2","schema":"test.record@1","author":"test","entity_type":"agent.decision","key":"9","payload":"APPROVE","commit_ts_ms":902,"valid_from_ms":902,"valid_to_ms":null,"refs":[{"edge_kind":"justified_by","target_stream":"uf.crash_test","target_type":"sensor.temp","target_key":"4","target_rev":1}]}|}
        in
        let req3_body =
          {|{"request_id":"req-3","schema":"test.record@1","author":"test","entity_type":"sensor.temp","key":"4","payload":"96C","commit_ts_ms":910,"valid_from_ms":905,"valid_to_ms":910,"refs":[]}|}
        in
        let post_append ~port body expected_lsn label =
          let code, resp = http_request ~port ~meth:"POST" ~path:"/v1/append" ~body () in
          check (code = 200 || code = 201)
            (Printf.sprintf "%s expected HTTP 200/201, got %d: %s" label code resp);
          let j = parse_json resp in
          check (jstring "outcome" j = "committed")
            (Printf.sprintf "%s expected outcome=committed: %s" label resp);
          check (jint64 "lsn" j = expected_lsn)
            (Printf.sprintf "%s expected lsn=%Ld: %s" label expected_lsn resp)
        in
        post_append ~port:port1 req1_body 1L "req-1";
        post_append ~port:port1 req2_body 2L "req-2";
        post_append ~port:port1 req3_body 3L "req-3";

        (* Phase 3: POST /v1/append-batch with 200 UF events *)
        let batch_buf = Buffer.create 32768 in
        Buffer.add_string batch_buf "{\"events\":[";
        for i = 1 to 200 do
          if i > 1 then Buffer.add_char batch_buf ',';
          Buffer.add_string batch_buf
            (Printf.sprintf
               {|{"request_id":"batch-%d","schema":"test.record@1","author":"test","entity_type":"uf.event","key":"ev-%d","payload":"payload-%d","commit_ts_ms":%d,"valid_from_ms":%d,"valid_to_ms":null,"refs":[]}|}
               i i i (1000 + i) (1000 + i))
        done;
        Buffer.add_string batch_buf "]}";
        let bcode, bresp =
          http_request ~port:port1 ~meth:"POST" ~path:"/v1/append-batch"
            ~body:(Buffer.contents batch_buf) ()
        in
        check (bcode = 200)
          (Printf.sprintf "append-batch expected HTTP 200, got %d: %s" bcode bresp);
        Printf.printf "  [2] Appended 3 bitemporal events + 200-event batch (committed_lsn=203)\n%!";

        (* Phase 4: Capture canonical_hash before crash at (2, 907) and (3, 907) *)
        let get_recon_hash ~port ~known_at ~valid_at =
          let path =
            Printf.sprintf "/v1/reconstruct?known_at=%d&valid_at=%d" known_at valid_at
          in
          let code, resp = http_request ~port ~meth:"GET" ~path () in
          check (code = 200)
            (Printf.sprintf "GET %s expected HTTP 200, got %d: %s" path code resp);
          let j = parse_json resp in
          jstring "canonical_hash" j
        in
        let hash_k2_before = get_recon_hash ~port:port1 ~known_at:2 ~valid_at:907 in
        let hash_k3_before = get_recon_hash ~port:port1 ~known_at:3 ~valid_at:907 in
        check (hash_k2_before <> hash_k3_before)
          "known_at=2 and known_at=3 hashes at valid_at=907 must differ";
        Printf.printf "  [3] Captured pre-crash canonical hashes: k2=%s k3=%s\n%!"
          (String.sub hash_k2_before 0 16) (String.sub hash_k3_before 0 16);

        (* Phase 5: Inject 19 bytes of corrupt torn tail AND send real SIGKILL (kill -9) *)
        let seg_path = Filename.concat tmp_dir "seg-00000001.rcl" in
        let torn_tail = "\x00\x00\x00\x50TORN_TAIL_BYTES" in
        check (String.length torn_tail = 19) "torn_tail must be exact 19 bytes";
        let fd = Unix.openfile seg_path [ Unix.O_WRONLY; Unix.O_APPEND ] 0 in
        Fun.protect
          ~finally:(fun () -> Unix.close fd)
          (fun () ->
            let written = Unix.write_substring fd torn_tail 0 19 in
            check (written = 19) "must write all 19 torn-tail bytes";
            Unix.fsync fd);
        Unix.kill pid1 Sys.sigkill;
        let dead_pid, status = waitpid_eintr pid1 in
        child_pid := None;
        check (dead_pid = pid1) "waitpid must reap killed recollectd";
        (match status with
        | Unix.WSIGNALED s when s = Sys.sigkill -> ()
        | Unix.WSIGNALED _ -> ()
        | _ -> failwith "expected recollectd to terminate via SIGKILL");
        Printf.printf "  [4] Injected 19-byte torn tail and killed recollectd (pid=%d) with SIGKILL\n%!"
          pid1;

        (* Phase 6: Restart recollectd on the exact same temp directory *)
        let port2 = pick_free_port () in
        let pid2 = spawn_daemon ~bin ~dir:tmp_dir ~port:port2 ~stream ~log_path in
        child_pid := Some pid2;
        let h_after = wait_for_health ~port:port2 ~timeout_s:5.0 in
        Printf.printf "  [5] Restarted recollectd (pid=%d, port=%d), /health OK\n%!" pid2 port2;

        (* Assertion 1: /health reports truncated_bytes_on_open=19 and committed_lsn=203 *)
        let trunc = jint64 "truncated_bytes_on_open" h_after in
        let clsn = jint64 "committed_lsn" h_after in
        check (trunc = 19L)
          (Printf.sprintf "expected truncated_bytes_on_open=19, got %Ld" trunc);
        check (clsn = 203L)
          (Printf.sprintf "expected committed_lsn=203, got %Ld" clsn);

        (* Assertion 2: /v1/verify returns ok=true *)
        let vcode, vresp = http_request ~port:port2 ~meth:"GET" ~path:"/v1/verify" () in
        check (vcode = 200)
          (Printf.sprintf "GET /v1/verify expected 200, got %d: %s" vcode vresp);
        check (jbool "ok" (parse_json vresp))
          (Printf.sprintf "/v1/verify expected ok=true: %s" vresp);

        (* Assertion 3: Re-sending req-1 identically returns HTTP 200, deduplicated=true, lsn=1 *)
        let dcode, dresp =
          http_request ~port:port2 ~meth:"POST" ~path:"/v1/append" ~body:req1_body ()
        in
        check (dcode = 200)
          (Printf.sprintf "req-1 dedup retry expected HTTP 200, got %d: %s" dcode dresp);
        let dj = parse_json dresp in
        check (jstring "outcome" dj = "committed")
          (Printf.sprintf "req-1 dedup expected committed: %s" dresp);
        check (jbool "deduplicated" dj)
          (Printf.sprintf "req-1 dedup expected deduplicated=true: %s" dresp);
        check (jint64 "lsn" dj = 1L)
          (Printf.sprintf "req-1 dedup expected lsn=1: %s" dresp);

        (* Assertion 4: Re-sending req-1 with mutated payload returns HTTP 409 & outcome=rejected *)
        let req1_mutated =
          {|{"request_id":"req-1","schema":"test.record@1","author":"test","entity_type":"sensor.temp","key":"4","payload":"999C-TAMPER","commit_ts_ms":901,"valid_from_ms":900,"valid_to_ms":null,"refs":[]}|}
        in
        let ccode, cresp =
          http_request ~port:port2 ~meth:"POST" ~path:"/v1/append" ~body:req1_mutated ()
        in
        check (ccode = 409)
          (Printf.sprintf "req-1 mutated retry expected HTTP 409, got %d: %s" ccode cresp);
        let cj = parse_json cresp in
        check (jstring "outcome" cj = "rejected")
          (Printf.sprintf "req-1 mutated retry expected outcome=rejected: %s" cresp);

        (* Assertion 5: Reconstruct canonical hashes match bit-for-bit after kill -9 *)
        let hash_k2_after = get_recon_hash ~port:port2 ~known_at:2 ~valid_at:907 in
        let hash_k3_after = get_recon_hash ~port:port2 ~known_at:3 ~valid_at:907 in
        check (hash_k2_after = hash_k2_before)
          (Printf.sprintf "known_at=2 hash mismatch after kill -9: before=%s after=%s"
             hash_k2_before hash_k2_after);
        check (hash_k3_after = hash_k3_before)
          (Printf.sprintf "known_at=3 hash mismatch after kill -9: before=%s after=%s"
             hash_k3_before hash_k3_after);

        (* Assertion 6: Brand-new req-post-crash commits cleanly at lsn=204 *)
        let post_crash_body =
          {|{"request_id":"req-post-crash","schema":"test.record@1","author":"test","entity_type":"sensor.temp","key":"4","payload":"40C-RECOVERED","commit_ts_ms":2000,"valid_from_ms":2000,"valid_to_ms":null,"refs":[]}|}
        in
        post_append ~port:port2 post_crash_body 204L "req-post-crash";

        Printf.printf "  [PASS] real kill -9 + 19-byte torn-tail recovery, dedup, conflict, hash parity & post-crash append\n%!"
      with exn ->
        let log_out = read_file_best_effort log_path in
        if log_out <> "" then
          Printf.eprintf "--- recollectd.log ---\n%s\n----------------------\n%!" log_out;
        raise exn)
