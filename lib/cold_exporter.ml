type format = Ndjson | Arrow of string

let fail = function Ok x -> x | Error e -> failwith e
let digest path = Digest.BLAKE256.to_hex (Digest.BLAKE256.file path)

let sync path =
  let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> Disk_io.fsync_fd fd)

let write path content =
  let fd =
    Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Disk_io.write_all fd (Bytes.of_string content) 0 (String.length content);
      Disk_io.fsync_fd fd)

let temp dir =
  let path, channel = Filename.open_temp_file ~temp_dir:dir ".export-" ".tmp" in
  close_out channel;
  Unix.unlink path;
  path

let remove path =
  try Unix.unlink path with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let manifest (s : Disk_store.stats) (segment : Disk_segment_index.t) output =
  String.concat "\n"
    [
      "recollect-export-v1-byte-strings";
      Frame_ndjson.string s.lineage;
      Frame_ndjson.string s.stream;
      string_of_int segment.id;
      segment.digest;
      digest output;
      "";
    ]

let read path = In_channel.with_open_bin path In_channel.input_all

let publish ~dir ~format ~frames ~output ~manifest_path ~contents =
  let staging = temp dir and source = temp dir and metadata = temp dir in
  Fun.protect
    ~finally:(fun () -> List.iter remove [ staging; source; metadata ])
    (fun () ->
      let ndjson =
        String.concat ""
          (List.map (fun f -> Frame_ndjson.encode f ^ "\n") frames)
      in
      (match format with
      | Ndjson -> write staging ndjson
      | Arrow executable ->
          write source ndjson;
          Arrow_adapter.convert ~executable ~source ~destination:staging;
          sync staging);
      write metadata (contents staging);
      Unix.link staging output;
      Unix.unlink staging;
      Disk_io.fsync_dir dir;
      Unix.link metadata manifest_path;
      Unix.unlink metadata;
      Disk_io.fsync_dir dir)

let export store ~dir ~format =
  try
    fail (Disk_io.mkdir_p dir);
    let stats = Disk_store.stats store in
    let suffix =
      match format with Ndjson -> ".ndjson" | Arrow _ -> ".arrows"
    in
    let one (segment : Disk_segment_index.t) =
      let frames = fail (Disk_store.segment_frames store ~segment:segment.id) in
      let output =
        Filename.concat dir (Printf.sprintf "seg-%08d%s" segment.id suffix)
      in
      let manifest_path = output ^ ".manifest" in
      let contents = manifest stats segment in
      (match (Sys.file_exists output, Sys.file_exists manifest_path) with
      | true, true ->
          if read manifest_path <> contents output then
            failwith "export manifest/content conflict"
      | false, false ->
          publish ~dir ~format ~frames ~output ~manifest_path ~contents
      | _ ->
          failwith
            "incomplete export artifacts; remove the derived pair and retry");
      output
    in
    Ok (List.map one (Disk_store.sealed_segments store))
  with
  | Failure e -> Error e
  | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
