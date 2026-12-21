open Recollect

let () =
  let peer_id = ref "peer-1" in
  let dir = ref "./recollect-peer-data" in
  let host = ref "127.0.0.1" in
  let port = ref 7501 in
  let stream = ref "uf.events" in
  let max_bytes = ref None in
  let specs =
    [
      ("--id", Arg.Set_string peer_id, "ID Peer identifier (default: peer-1)");
      ("--dir", Arg.Set_string dir, "PATH Store data directory");
      ("--host", Arg.Set_string host, "ADDRESS Listen address (default: 127.0.0.1)");
      ("--port", Arg.Set_int port, "PORT TCP listen port (default: 7501)");
      ("--stream", Arg.Set_string stream, "NAME Stream identifier (default: uf.events)");
      ( "--max-bytes",
        Arg.Int (fun n -> max_bytes := Some n),
        "BYTES Optional maximum segment size in bytes" );
    ]
  in
  let usage =
    "recollect_peer --id PEER_ID --dir PATH --port PORT [--host ADDRESS] [--stream NAME] [--max-bytes BYTES]"
  in
  Arg.parse specs
    (fun anon ->
      Printf.eprintf "recollect_peer: unexpected positional argument: %s\n%!" anon;
      exit 2)
    usage;
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let stop = ref false in
  let on_signal _sig = stop := true in
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
  let on_ready bound_port =
    Printf.printf
      "recollect_peer id=%s listening on %s:%d dir=%s stream=%s\n%!"
      !peer_id !host bound_port !dir !stream
  in
  match
    Net_peer.serve ~peer_id:!peer_id ~dir:!dir ~port:!port ~host:!host
      ~stream:!stream ?max_bytes:!max_bytes ~stop ~on_ready ()
  with
  | Ok () -> ()
  | Error msg ->
      Printf.eprintf "recollect_peer(%s): fatal error: %s\n%!" !peer_id msg;
      exit 1
