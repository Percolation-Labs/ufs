open Recollect

let run dir output format =
  if not (Sys.file_exists (Filename.concat dir "meta.rcl")) then (
    prerr_endline "existing store metadata required";
    exit 2);
  match Disk_store.open_store ~dir () with
  | Error e ->
      prerr_endline e;
      exit 1
  | Ok store -> (
      let result =
        Fun.protect
          ~finally:(fun () -> Disk_store.close store)
          (fun () -> Cold_exporter.export store ~dir:output ~format)
      in
      match result with
      | Ok paths -> List.iter print_endline paths
      | Error e ->
          prerr_endline e;
          exit 1)

let () =
  let dir = ref ""
  and output = ref ""
  and format = ref "ndjson"
  and duckdb = ref "duckdb" in
  Arg.parse
    [
      ( "--dir",
        Arg.Set_string dir,
        "PATH Existing store (must not be served concurrently)" );
      ("--out", Arg.Set_string output, "PATH Derived output directory");
      ("--output", Arg.Set_string output, "PATH Derived output directory");
      ("--format", Arg.Set_string format, "ndjson|arrow");
      ("--duckdb", Arg.Set_string duckdb, "PATH DuckDB executable (Arrow only)");
    ]
    (fun _ -> raise (Arg.Bad "unexpected argument"))
    "recollect_export --dir STORE --output DIRECTORY [--format ndjson|arrow]";
  if !dir = "" || !output = "" then (
    prerr_endline "--dir and --output are required";
    exit 2);
  let format =
    match !format with
    | "ndjson" -> Cold_exporter.Ndjson
    | "arrow" -> Cold_exporter.Arrow !duckdb
    | _ ->
        prerr_endline "format must be ndjson or arrow";
        exit 2
  in
  run !dir !output format
