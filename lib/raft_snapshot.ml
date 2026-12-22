(* Streaming digest-verified RCL1 segment snapshot export and installation. *)

open Disk_io

type segment_spec = { id : int; bytes : int; digest_hex : string }

type manifest = {
  lineage : string;
  stream : string;
  committed_lsn : int64;
  raft_index : int64;
  raft_term : int64;
  conf_state : Raft_core.conf_state;
  segments : segment_spec list;
  manifest_digest : string;
}

let seg_name id = Printf.sprintf "seg-%08d.rcl" id

let digest_file_prefix path n =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        if (Unix.fstat fd).Unix.st_size < n then Error "segment shorter than committed extent"
        else
          let buf = Bytes.create n in
          if not (read_exact_fd fd buf 0 n) then Error "short read on segment"
          else Ok (Crc.blake2b_256_hex [ Bytes.unsafe_to_string buf ]))
  with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let compute_manifest_digest ~lineage ~stream ~committed_lsn ~raft_index ~raft_term segs =
  Crc.blake2b_256_hex
    ([ lineage; stream; Int64.to_string committed_lsn; Int64.to_string raft_index; Int64.to_string raft_term ]
    @ List.map (fun s -> Printf.sprintf "%d:%d:%s" s.id s.bytes s.digest_hex) segs)

let export_manifest ~dir store ~raft_index ~raft_term ~conf_state =
  let st = Disk_store.stats store in
  let rec build id acc = function
    | [] -> Ok (List.rev acc)
    | n :: rest -> (
        match digest_file_prefix (Filename.concat dir (seg_name id)) n with
        | Error e -> Error e
        | Ok digest_hex -> build (id + 1) ({ id; bytes = n; digest_hex } :: acc) rest)
  in
  match build 1 [] (Disk_store.segment_extents store) with
  | Error e -> Error e
  | Ok segments ->
      let manifest_digest =
        compute_manifest_digest ~lineage:st.lineage ~stream:st.stream
          ~committed_lsn:st.committed_lsn ~raft_index ~raft_term segments
      in
      let m =
        { lineage = st.lineage; stream = st.stream; committed_lsn = st.committed_lsn;
          raft_index; raft_term; conf_state; segments; manifest_digest }
      in
      let meta : Raft_core.snapshot_meta =
        { index = raft_index; term = raft_term; conf_state; lineage = st.lineage;
          committed_lsn = st.committed_lsn; manifest_digest }
      in
      Ok (m, meta)

let read_segment_chunk ~dir ~segment ~offset ~length =
  if segment < 1 || offset < 0 || length < 0 then Error "invalid chunk bounds"
  else
    try
      let fd = Unix.openfile (Filename.concat dir (seg_name segment)) [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          if offset + length > (Unix.fstat fd).Unix.st_size then Error "chunk past segment end"
          else (
            ignore (Unix.lseek fd offset Unix.SEEK_SET);
            let buf = Bytes.create length in
            if not (read_exact_fd fd buf 0 length) then Error "short chunk read"
            else Ok (Bytes.unsafe_to_string buf)))
    with Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let put_u32 b v =
  let t = Bytes.create 4 in
  Bytes.set_int32_be t 0 (Int32.of_int v);
  Buffer.add_bytes b t

let put_u64 b v =
  let t = Bytes.create 8 in
  Bytes.set_int64_be t 0 v;
  Buffer.add_bytes b t

let put_s b s =
  put_u32 b (String.length s);
  Buffer.add_string b s

let encode_manifest m =
  let b = Buffer.create 128 in
  Buffer.add_string b "RCLN\000\001";
  put_s b m.lineage;
  put_s b m.stream;
  put_u64 b m.committed_lsn;
  put_u64 b m.raft_index;
  put_u64 b m.raft_term;
  put_s b (Raft_core_wire.encode_conf_state m.conf_state);
  put_u32 b (List.length m.segments);
  List.iter (fun s -> put_u32 b s.id; put_u32 b s.bytes; put_s b s.digest_hex) m.segments;
  put_s b m.manifest_digest;
  Buffer.contents b

let decode_manifest s =
  if String.length s < 10 || String.sub s 0 6 <> "RCLN\000\001" then
    Error "invalid snapshot manifest magic"
  else
    let pos = ref 6 in
    let get_u32 () =
      if !pos + 4 > String.length s then failwith "truncated u32";
      let v = Int32.to_int (String.get_int32_be s !pos) in
      pos := !pos + 4;
      if v < 0 then failwith "negative u32";
      v
    in
    let get_u64 () =
      if !pos + 8 > String.length s then failwith "truncated u64";
      let v = String.get_int64_be s !pos in
      pos := !pos + 8;
      v
    in
    let get_s () =
      let n = get_u32 () in
      if !pos + n > String.length s then failwith "truncated string";
      let out = String.sub s !pos n in
      pos := !pos + n;
      out
    in
    try
      let lineage = get_s () and stream = get_s () in
      let committed_lsn = get_u64 () and raft_index = get_u64 () and raft_term = get_u64 () in
      let conf_state =
        match Raft_core_wire.decode_conf_state (get_s ()) with Ok cs -> cs | Error e -> failwith e
      in
      let count = get_u32 () in
      let segments =
        List.init count (fun _ ->
            let id = get_u32 () in
            let bytes = get_u32 () in
            { id; bytes; digest_hex = get_s () })
      in
      let manifest_digest = get_s () in
      if !pos <> String.length s then Error "trailing bytes in manifest"
      else
        let expected =
          compute_manifest_digest ~lineage ~stream ~committed_lsn ~raft_index ~raft_term segments
        in
        if expected <> manifest_digest then Error "manifest digest mismatch"
        else Ok { lineage; stream; committed_lsn; raft_index; raft_term; conf_state; segments; manifest_digest }
    with Failure msg -> Error msg

let fetch_segment_to_file ~dst ~spec ~chunk_size ~fetch_chunk =
  let fd = Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  let res =
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        let rec loop off =
          if off >= spec.bytes then (fsync_fd fd; Ok ())
          else
            let len = min chunk_size (spec.bytes - off) in
            match fetch_chunk ~segment:spec.id ~offset:off ~length:len with
            | Error e -> Error e
            | Ok chunk ->
                if String.length chunk <> len then Error "unexpected chunk length"
                else (write_all fd (Bytes.unsafe_of_string chunk) 0 len; loop (off + len))
        in
        loop 0)
  in
  match res with
  | Error e -> Error e
  | Ok () -> (
      match digest_file_prefix dst spec.bytes with
      | Ok d when d = spec.digest_hex -> Ok ()
      | Ok _ -> Error (Printf.sprintf "segment %d digest mismatch" spec.id)
      | Error e -> Error e)

let copy_prefix ~src ~dst ~bytes =
  let sfd = Unix.openfile src [ Unix.O_RDONLY ] 0 in
  let dfd = Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close sfd with Unix.Unix_error _ -> ());
      try Unix.close dfd with Unix.Unix_error _ -> ())
    (fun () ->
      let buf = Bytes.create bytes in
      if not (read_exact_fd sfd buf 0 bytes) then Error "short local segment copy"
      else (write_all dfd buf 0 bytes; fsync_fd dfd; Ok ()))

let clear_stage stage =
  if Sys.file_exists stage && Sys.is_directory stage then
    Array.iter
      (fun name -> try Unix.unlink (Filename.concat stage name) with Unix.Unix_error _ -> ())
      (Sys.readdir stage)

let swap_staged ~dir ~stage ~meta ~store ?max_bytes ?max_segment_bytes (m : manifest) =
  let marker = Filename.concat stage ".commit-pending" in
  let mfd = Unix.openfile marker [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Fun.protect ~finally:(fun () -> try Unix.close mfd with Unix.Unix_error _ -> ()) (fun () ->
      write_all mfd (Bytes.of_string m.manifest_digest) 0 (String.length m.manifest_digest);
      fsync_fd mfd);
  fsync_dir stage;
  Disk_store.close store;
  List.iter
    (fun spec ->
      let name = seg_name spec.id in
      Unix.rename (Filename.concat stage name) (Filename.concat dir name))
    m.segments;
  let rec clean id =
    let p = Filename.concat dir (seg_name id) in
    if Sys.file_exists p then ((try Unix.unlink p with Unix.Unix_error _ -> ()); clean (id + 1))
  in
  clean (List.length m.segments + 1);
  match Disk_meta.write_meta_atomic ~dir ~meta_path:(Filename.concat dir "meta.rcl") meta with
  | Error e -> Error e
  | Ok () ->
      fsync_dir dir;
      (try Unix.unlink marker with Unix.Unix_error _ -> ());
      (try Unix.rmdir stage with Unix.Unix_error _ -> ());
      Disk_store.open_store ~dir ?max_bytes ~stream:m.stream ~lineage:m.lineage ?max_segment_bytes ()

let install_from_chunks ~dir ?max_bytes ?max_segment_bytes ~store ~manifest ~chunk_size ~fetch_chunk () =
  if manifest.segments = [] then Error "empty snapshot manifest"
  else
    let stage = Filename.concat dir ".snap-stage" in
    match mkdir_p stage with
    | Error e -> Error e
    | Ok () ->
        clear_stage stage;
        let fetched = ref 0 in
        let rec prepare = function
          | [] -> Ok ()
          | spec :: rest ->
              let local = Filename.concat dir (seg_name spec.id) in
              let staged = Filename.concat stage (seg_name spec.id) in
              let reuse =
                Sys.file_exists local
                && match digest_file_prefix local spec.bytes with Ok d -> d = spec.digest_hex | Error _ -> false
              in
              let step =
                if reuse then copy_prefix ~src:local ~dst:staged ~bytes:spec.bytes
                else (incr fetched; fetch_segment_to_file ~dst:staged ~spec ~chunk_size ~fetch_chunk)
              in
              (match step with Ok () -> prepare rest | Error e -> Error e)
        in
        (match prepare manifest.segments with
        | Error e -> Error e
        | Ok () ->
            let extents = List.map (fun s -> s.bytes) manifest.segments in
            let meta : Disk_meta.t =
              { lineage = manifest.lineage; stream = manifest.stream;
                epoch = max 1L manifest.raft_term; committed_lsn = manifest.committed_lsn;
                committed_bytes = Some (List.fold_left ( + ) 0 extents); max_bytes; segments = extents;
                applied_raft_index = manifest.raft_index; applied_raft_term = manifest.raft_term }
            in
            let valid =
              try
                let recs = Disk_recovery.scan_files stage meta in
                if (List.hd (List.rev recs)).last_lsn <> manifest.committed_lsn then
                  Error "snapshot committed_lsn mismatch"
                else Ok ()
              with Failure e -> Error e | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)
            in
            (match valid with
            | Error e -> Error e
            | Ok () -> (
                match swap_staged ~dir ~stage ~meta ~store ?max_bytes ?max_segment_bytes manifest with
                | Ok reopened -> Ok (reopened, !fetched)
                | Error e -> Error e)))
