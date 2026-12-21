open Recollect

let check b msg = if not b then failwith msg

let ok = function
  | Ok x -> x
  | Error e -> failwith (Net_peer.string_of_peer_error e)

let peers = ref []

let spawn () =
  let dir = Filename.temp_file "quorum-peer" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let rd, wr = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
      Unix.close rd;
      let ready port =
        let out = Unix.out_channel_of_descr wr in
        output_binary_int out port;
        flush out;
        close_out out
      in
      ignore (Net_peer.serve ~peer_id:dir ~dir ~port:0 ~on_ready:ready ());
      exit 0
  | pid ->
      Unix.close wr;
      let ch = Unix.in_channel_of_descr rd in
      let port = input_binary_int ch in
      close_in ch;
      peers := pid :: !peers;
      { Net_peer.peer_id = dir; host = "127.0.0.1"; port }

let frame lsn request =
  Frame.make ~epoch:1L ~lsn ~request_id:request ~prev_key_lsn:None ~rev:1L
    ~commit_ts_ms:1L ~valid_from_ms:1L ~entity_type:"test" ~key:request ~schema:"test.record@1" ~author:"test"
    ~prev_frame_crc:0l "value"

let call ps f =
  Net_peer.Client.quorum_append ~peers:ps ~qa:2 ~epoch:1L ~lac:0L f

let () =
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun pid ->
          Unix.kill pid Sys.sigkill;
          ignore (Unix.waitpid [] pid))
        !peers)
    (fun () ->
      let a = spawn () and b = spawn () and c = spawn () in
      let rejected = function
        | Error (Net_peer.Rejected _, _) -> true
        | _ -> false
      in
      check
        (rejected (call [ a; a; b ] (frame 1L "one")))
        "duplicate identities must refuse";
      let alias = { a with Net_peer.peer_id = "alias" } in
      check
        (rejected (call [ a; alias; b ] (frame 1L "one")))
        "duplicate endpoints must refuse";
      let fresh = ok (Net_peer.Client.ping ~host:a.host ~port:a.port ()) in
      check (fresh.durable_lsn = 0L) "invalid ensemble must not write";
      (match call [ a; b; c ] (frame 1L "one") with
      | Ok _ -> ()
      | _ -> failwith "valid quorum");
      (match call [ a; b; c ] (frame 1L "one") with
      | Ok r ->
          check
            (List.for_all (fun (_, ack) -> ack.Net_peer.deduplicated) r.acks)
            "retry"
      | _ -> failwith "retry quorum");
      (match call [ a; b; c ] (frame 2L "one") with
      | Error (Net_peer.Unresolved _, _) -> ()
      | _ -> failwith "wrong retry LSN counted");
      (match call [ a; b; c ] { (frame 1L "one") with Frame.rev = 2L } with
      | Error (Net_peer.Unresolved _, _) -> ()
      | _ -> failwith "wrong revision counted");
      ignore (ok (Net_peer.Client.fence ~host:c.host ~port:c.port ~epoch:1L ()));
      (match call [ a; b; c ] (frame 2L "two") with
      | Error (Net_peer.Fenced _, _) -> ()
      | _ -> failwith "fence hidden by apparent quorum");
      print_endline
        "PASS: distinct peers, valid retries, mismatched LSN and fencing \
         precedence")
