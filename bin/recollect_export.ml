open Recollect

let fail_msg e = prerr_endline e; exit 1

let with_store dir f =
  if not (Sys.file_exists (Filename.concat dir "meta.rcl")) then (
    prerr_endline "existing store metadata required"; exit 2);
  match Disk_store.open_store ~dir () with
  | Error e -> fail_msg e
  | Ok store -> Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () -> f store)

let run_export dir output format =
  with_store dir (fun store ->
      match Cold_exporter.export store ~dir:output ~format with
      | Ok paths -> List.iter print_endline paths
      | Error e -> fail_msg e)

let run_backup_drill dir output restore_dir max_segs max_bytes =
  with_store dir (fun store ->
      match Backup_drill.backup_store store ~backup_dir:output () with
      | Error e -> fail_msg ("backup failed: " ^ e)
      | Ok man ->
          Printf.printf "backup ok: lsn=%Ld records=%d blake2b=%s\n%!"
            man.committed_lsn man.record_count man.blake2b_256;
          (match restore_dir with
          | None -> ()
          | Some rdir -> (
              match Backup_drill.restore_and_verify ~backup_dir:output ~restore_dir:rdir () with
              | Error e -> fail_msg ("restore drill failed: " ^ e)
              | Ok rep ->
                  print_endline (Http_json.json_to_string (Backup_drill.report_to_json rep))));
          if max_segs <> None || max_bytes <> None then
            let policy : Retention.policy =
              { max_segments = max_segs; max_bytes; min_keep_lsn = man.committed_lsn }
            in
            match Retention.plan_gc ~dir store ~policy ~verified_backup_lsn:man.committed_lsn () with
            | Error e -> fail_msg ("retention plan failed: " ^ e)
            | Ok plan ->
                Printf.printf "retention plan: eligible_segments=%d reclaimable_bytes=%d safe_watermark=%Ld new_min_retained_lsn=%Ld\n%!"
                  (List.length plan.eligible_segments) plan.bytes_reclaimable
                  plan.safe_watermark_lsn plan.new_min_retained_lsn)

let () =
  let dir = ref "" and output = ref "" and format = ref "ndjson" and duckdb = ref "duckdb" in
  let backup_drill = ref false and restore_to = ref None in
  let max_segs = ref None and max_bytes = ref None in
  Arg.parse
    [
      ("--dir", Arg.Set_string dir, "PATH Existing store (must not be served concurrently)");
      ("--out", Arg.Set_string output, "PATH Derived output or backup directory");
      ("--output", Arg.Set_string output, "PATH Derived output or backup directory");
      ("--format", Arg.Set_string format, "ndjson|arrow");
      ("--duckdb", Arg.Set_string duckdb, "PATH DuckDB executable (Arrow only)");
      ("--backup-drill", Arg.Set backup_drill, "Create verified backup bundle (with optional --restore-to drill)");
      ("--restore-to", Arg.String (fun s -> restore_to := Some s), "PATH Target directory for point-in-time restore drill");
      ("--retention-max-segments", Arg.Int (fun n -> max_segs := Some n), "N Compute safe retention GC plan keeping at most N sealed segments");
      ("--retention-max-bytes", Arg.Int (fun n -> max_bytes := Some n), "BYTES Compute safe retention GC plan under BYTES");
    ]
    (fun _ -> raise (Arg.Bad "unexpected argument"))
    "recollect_export --dir STORE --output DIR [--format ndjson|arrow] [--backup-drill --restore-to DIR]";
  if !dir = "" || !output = "" then (prerr_endline "--dir and --output are required"; exit 2);
  if !backup_drill then run_backup_drill !dir !output !restore_to !max_segs !max_bytes
  else if !restore_to <> None || !max_segs <> None || !max_bytes <> None then (
    prerr_endline "--restore-to and --retention-* require --backup-drill"; exit 2)
  else
    let format =
      match !format with
      | "ndjson" -> Cold_exporter.Ndjson
      | "arrow" -> Cold_exporter.Arrow !duckdb
      | _ -> prerr_endline "format must be ndjson or arrow"; exit 2
    in
    run_export !dir !output format
