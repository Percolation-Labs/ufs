type config = {
  lineage : string;
  stream : string;
  epoch : int64;
  qa : int;
  peers : Net_peer.peer_addr list;
}

type state = { config : config; pending : Frame.t option }

let filename dir = Filename.concat dir "coordinator.rcl"
let max_manifest_bytes = 16 * 1024 * 1024

let protect f =
  try Ok (f ()) with
  | Failure message | Sys_error message -> Error message
  | Unix.Unix_error (e, call, _) -> Error (call ^ ": " ^ Unix.error_message e)
  | Invalid_argument message -> Error ("invalid coordinator state: " ^ message)

let add_field buffer value =
  let length = Bytes.create 4 in
  Bytes.set_int32_le length 0 (Int32.of_int (String.length value));
  Buffer.add_bytes buffer length;
  Buffer.add_string buffer value

let encode state =
  let b = Buffer.create 256 in
  let add = add_field b in
  let c = state.config in
  List.iter add
    [
      c.lineage;
      c.stream;
      Int64.to_string c.epoch;
      string_of_int c.qa;
      string_of_int (List.length c.peers);
    ];
  List.iter
    (fun (p : Net_peer.peer_addr) ->
      List.iter add [ p.peer_id; p.host; string_of_int p.port ])
    c.peers;
  add (match state.pending with None -> "" | Some f -> Frame.encode_record f);
  let body = Buffer.contents b in
  if String.length body > max_manifest_bytes then
    failwith "coordinator manifest exceeds size limit";
  let crc = Bytes.create 4 in
  Bytes.set_int32_le crc 0 (Crc.crc32c body);
  "RCA1" ^ Bytes.to_string crc ^ body

let fields body =
  let position = ref 0 in
  let next () =
    let remaining = String.length body - !position in
    if remaining < 4 then failwith "truncated coordinator manifest";
    let length = Int32.to_int (String.get_int32_le body !position) in
    if length < 0 || length > remaining - 4 then
      failwith "invalid coordinator field length";
    position := !position + 4;
    let value = String.sub body !position length in
    position := !position + length;
    value
  in
  (next, fun () -> !position = String.length body)

let decode_peers next count =
  if count <= 0 || count > 1024 then failwith "invalid coordinator peer count";
  List.init count (fun _ ->
      let peer_id = next () in
      let host = next () in
      let port = int_of_string (next ()) in
      if peer_id = "" || host = "" || port < 1 || port > 65535 then
        failwith "invalid coordinator peer address";
      { Net_peer.peer_id; host; port })

let decode data =
  if String.length data < 8 || String.sub data 0 4 <> "RCA1" then
    failwith "invalid coordinator manifest header";
  let body = String.sub data 8 (String.length data - 8) in
  if Crc.crc32c body <> String.get_int32_le data 4 then
    failwith "coordinator manifest CRC mismatch";
  let next, finished = fields body in
  let lineage = next () in
  let stream = next () in
  let epoch = Int64.of_string (next ()) in
  let qa = int_of_string (next ()) in
  let peers = decode_peers next (int_of_string (next ())) in
  if
    lineage = "" || stream = "" || epoch <= 0L || qa <= 0
    || qa > List.length peers
  then failwith "invalid coordinator identity";
  let pending =
    match next () with
    | "" -> None
    | encoded -> (
        match Frame.decode_record encoded with
        | Ok frame -> Some frame
        | Error message -> failwith message)
  in
  if not (finished ()) then failwith "trailing coordinator manifest bytes";
  { config = { lineage; stream; epoch; qa; peers }; pending }

let load ~dir =
  let path = filename dir in
  match
    protect (fun () ->
        let channel = open_in_bin path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () ->
            let size = in_channel_length channel in
            if size > max_manifest_bytes + 8 then
              failwith "coordinator manifest too large";
            decode (really_input_string channel size)))
  with
  | Ok state -> Ok (Some state)
  | Error message -> (
      (* Only true absence is initialization; permission and corruption errors
         must not silently create a new authority. *)
      try
        ignore (Unix.lstat path);
        Error message
      with
      | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok None
      | Unix.Unix_error _ -> Error message)

let save ~dir state =
  protect (fun () ->
      let contents = encode state in
      ignore (decode contents);
      let temporary, channel =
        Filename.open_temp_file ~temp_dir:dir "coordinator-" ".tmp"
      in
      Fun.protect
        ~finally:(fun () ->
          close_out_noerr channel;
          try Unix.unlink temporary
          with Unix.Unix_error (Unix.ENOENT, _, _) -> ())
        (fun () ->
          output_string channel contents;
          flush channel;
          Disk_io.fsync_fd (Unix.descr_of_out_channel channel);
          close_out channel;
          Unix.rename temporary (filename dir);
          Disk_io.fsync_dir dir))
