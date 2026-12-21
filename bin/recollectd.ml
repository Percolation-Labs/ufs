open Recollect

let () =
  let dir = ref "./recollect-data" in
  let port = ref 7420 in
  let stream = ref "uf.events" in
  let max_bytes = ref None in
  let specs =
    [
      ("--dir", Arg.Set_string dir, "PATH Store data directory (default: ./recollect-data)");
      ("--port", Arg.Set_int port, "PORT HTTP listen port on 127.0.0.1 (default: 7420)");
      ("--stream", Arg.Set_string stream, "NAME Stream identifier (default: uf.events)");
      ( "--max-bytes",
        Arg.Int (fun n -> max_bytes := Some n),
        "BYTES Optional maximum segment size in bytes" );
    ]
  in
  let usage =
    "recollectd [--dir PATH] [--port PORT] [--stream NAME] [--max-bytes BYTES]"
  in
  Arg.parse specs
    (fun anon ->
      Printf.eprintf "unexpected positional argument: %s\n%!" anon;
      exit 2)
    usage;
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let stop = ref false in
  let on_signal _sig = stop := true in
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
  match Disk_store.open_store ~dir:!dir ?max_bytes:!max_bytes ~stream:!stream () with
  | Error msg ->
      Printf.eprintf "recollectd: failed to open store at %s: %s\n%!" !dir msg;
      exit 1
  | Ok store ->
      Fun.protect
        ~finally:(fun () -> Disk_store.close store)
        (fun () ->
          let st = Disk_store.stats store in
          let on_ready bound_port =
            Printf.printf
              "recollectd listening on http://127.0.0.1:%d dir=%s stream=%s lineage=%s epoch=%Ld committed_lsn=%Ld records=%d\n"
              bound_port !dir st.stream st.lineage st.epoch st.committed_lsn
              st.record_count;
            flush stdout
          in
          Http_server.serve ~host:"127.0.0.1" ~stop ~on_ready ~port:!port store)
