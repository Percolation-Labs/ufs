open Recollect

let ok = function Ok x -> x | Error e -> failwith e

let rec cleanup dir =
  Array.iter
    (fun name ->
      let path = Filename.concat dir name in
      if Sys.is_directory path then cleanup path else Unix.unlink path)
    (Sys.readdir dir);
  Unix.rmdir dir

let write path text =
  Out_channel.with_open_bin path (fun c -> output_string c text)

let populate store =
  for i = 1 to 8 do
    let id = string_of_int i in
    let input : Disk_store.append_input =
      {
        request_id = id;
        commit_ts_ms = 1L;
        valid_from_ms = 1L;
        valid_to_ms = None;
        entity_type = "test";
        key = id;
        kind = Frame.Live;
        schema = "test.record@1";
        author = "test";
        basis = [];
        refs = [];
        payload = "literal\\n\n\255" ^ String.make 90 'x'; expected_rev = None; expected_lsn = None;
      }
    in
    assert (
      match Disk_store.append store input with
      | Disk_store.Committed _ -> true
      | _ -> false)
  done

let check_exports dir store =
  let active = (Disk_store.stats store).segment_path in
  let before = Digest.BLAKE256.file active in
  let out = Filename.concat dir "exports" in
  let paths =
    ok (Cold_exporter.export store ~dir:out ~format:Cold_exporter.Ndjson)
  in
  assert (paths <> []);
  assert (List.length paths = List.length (Disk_store.sealed_segments store));
  assert (
    paths
    = ok (Cold_exporter.export store ~dir:out ~format:Cold_exporter.Ndjson));
  assert (Digest.BLAKE256.file active = before);
  let path = List.hd paths in
  let original = In_channel.with_open_bin path In_channel.input_all in
  assert (String.for_all (fun c -> Char.code c < 128) original);
  write path (original ^ "corrupt");
  assert (
    Result.is_error
      (Cold_exporter.export store ~dir:out ~format:Cold_exporter.Ndjson));
  write path original;
  assert (
    Result.is_error
      (Cold_exporter.export store ~dir:out
         ~format:(Cold_exporter.Arrow "/missing/duckdb")));
  assert (Digest.BLAKE256.file active = before)

let exercise dir =
  let store =
    ok
      (Disk_store.open_store
         ~dir:(Filename.concat dir "store")
         ~max_segment_bytes:512 ())
  in
  Fun.protect
    ~finally:(fun () -> Disk_store.close store)
    (fun () ->
      populate store;
      check_exports dir store)

let () =
  let dir = Filename.temp_file "ufs-export-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  Fun.protect ~finally:(fun () -> cleanup dir) (fun () -> exercise dir);
  print_endline
    "Cold export sealed-only, retry, binary JSON, tamper and missing-adapter \
     checks passed"
