open Recollect

let fail message =
  Printf.eprintf "recollectd: %s\n%!" message;
  exit 1

let peer text : Net_peer.peer_addr =
  try
    let at = String.index text '@' in
    let colon = String.rindex text ':' in
    let peer_id = String.sub text 0 at in
    let host = String.sub text (at + 1) (colon - at - 1) in
    let port =
      int_of_string
        (String.sub text (colon + 1) (String.length text - colon - 1))
    in
    if peer_id = "" || host = "" || port < 1 || port > 65535 then raise Exit;
    { peer_id; host; port }
  with Not_found | Invalid_argument _ | Failure _ | Exit ->
    raise (Arg.Bad "--peers expects id@host:port,id@host:port,...")

let serve ~host ~port ~dir store backend close =
  let stop = ref false in
  List.iter
    (fun signal ->
      Sys.set_signal signal (Sys.Signal_handle (fun _ -> stop := true)))
    [ Sys.sigint; Sys.sigterm ];
  let on_ready bound_port =
    let st = Disk_store.stats store in
    Printf.printf
      "recollectd listening on http://%s:%d dir=%s stream=%s lineage=%s \
       committed_lsn=%Ld records=%d\n\
       %!"
      host bound_port dir st.stream st.lineage st.committed_lsn st.record_count
  in
  Fun.protect ~finally:close (fun () ->
      Http_server.serve ~host ~stop ~on_ready ?backend ~port store)

let start ~dir ~host ~port ~stream ~max_bytes ~max_segment_bytes ~peers ~qa
    ~epoch =
  match peers with
  | [] -> (
      match
        Disk_store.open_store ~dir ?max_bytes ?max_segment_bytes ~stream ()
      with
      | Error e -> fail e
      | Ok store ->
          serve ~host ~port ~dir store None (fun () -> Disk_store.close store))
  | peers -> (
      if max_bytes <> None || max_segment_bytes <> None then
        fail
          "cluster mode configures storage capacity on peers; local size flags \
           are unsupported";
      let qa = Option.value qa ~default:((List.length peers / 2) + 1) in
      match Cluster_client.open_client ~dir ~stream ~peers ~qa ~epoch () with
      | Error e -> fail e
      | Ok client ->
          let append = Cluster_client.append client in
          let backend : Http_server.backend =
            {
              append;
              append_batch = List.map append;
              verify = (fun () -> Cluster_client.verify client);
            }
          in
          serve ~host ~port ~dir (Cluster_client.store client) (Some backend)
            (fun () -> Cluster_client.close client))

let () =
  let dir = ref "./recollect-data" and host = ref "127.0.0.1" in
  let port = ref 7420 and stream = ref "uf.events" in
  let max_bytes = ref None and max_segment_bytes = ref None in
  let peers = ref [] and qa = ref None and epoch = ref 1L in
  let specs =
    [
      ( "--host",
        Arg.Set_string host,
        "ADDRESS Listen address (default: 127.0.0.1)" );
      ( "--dir",
        Arg.Set_string dir,
        "PATH Store or fixed-coordinator journal directory" );
      ("--port", Arg.Set_int port, "PORT HTTP listen port (default: 7420)");
      ( "--stream",
        Arg.Set_string stream,
        "NAME Stream identifier (default: uf.events)" );
      ( "--max-bytes",
        Arg.Int (fun n -> max_bytes := Some n),
        "BYTES Local store capacity" );
      ( "--max-segment-bytes",
        Arg.Int (fun n -> max_segment_bytes := Some n),
        "BYTES Local segment rolling threshold" );
      ( "--peers",
        Arg.String
          (fun s -> peers := List.map peer (String.split_on_char ',' s)),
        "ENSEMBLE Fixed comma-separated id@host:port peers; requires durable \
         coordinator directory" );
      ( "--quorum",
        Arg.Int (fun n -> qa := Some n),
        "N Cluster acknowledgement quorum (default: majority)" );
      ( "--epoch",
        Arg.String
          (fun s ->
            try epoch := Int64.of_string s
            with Failure _ -> raise (Arg.Bad "invalid epoch")),
        "N Fixed coordinator epoch (default: 1; not automatic failover)" );
    ]
  in
  Arg.parse specs
    (fun s -> raise (Arg.Bad ("unexpected positional argument: " ^ s)))
    "recollectd [--dir PATH] [--port PORT] [--peers ENSEMBLE --quorum N \
     --epoch N]";
  if !peers = [] && (!qa <> None || !epoch <> 1L) then
    fail "--quorum/--epoch require --peers";
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  start ~dir:!dir ~host:!host ~port:!port ~stream:!stream ~max_bytes:!max_bytes
    ~max_segment_bytes:!max_segment_bytes ~peers:!peers ~qa:!qa ~epoch:!epoch
