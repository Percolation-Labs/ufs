(* UFS-PROV-1 provenance, UFS-TIME-1 stream scoping and projector identity.
   Each check names the counterexample it rejects. *)
open Recollect

let check cond msg = if not cond then failwith ("ASSERTION FAILED: " ^ msg)
let ok = function Ok x -> x | Error e -> failwith e

let raises_invalid f =
  match f () with _ -> false | exception Invalid_argument _ -> true

let temp_dir name =
  let dir = Filename.temp_file name "" in
  Sys.remove dir;
  dir

let unhex s =
  String.init (String.length s / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))

(* Encoded by the codec at 98c1b2d, before provenance existed. *)
let legacy_v1_hex =
  "52434c4601000000066c696e2d7631000000066c656761637900000000000000010000000000000001000000056f6c642d3100000000000000000100000000000000640000000000000064000000000673656e736f72000000016b0000000001000000056369746573000000066c65676163790000000673656e736f72000000016a0100000000000000010000000a76312d7061796c6f616444bc2e47fe28422d0000000023ee8647"

let test_legacy_frames_remain_readable () =
  let bytes = unhex legacy_v1_hex in
  let f = ok (Frame.decode_record bytes) in
  check (f.format = Frame.Legacy_v1) "legacy frame must decode as Legacy_v1";
  check (f.schema = "" && f.author = "" && f.basis = []) "legacy frame has no provenance";
  check (f.payload = "v1-payload" && f.key = "k") "legacy fields survive decoding";
  check (Frame.verify ~expected_prev_crc:0l f) "legacy frame must still verify its chain";
  check (Frame.encode_record f = bytes) "legacy frame must re-encode byte-identically";
  Printf.printf "  [PASS] legacy v1 frames decode, verify and re-encode unchanged\n"

let basis_cursor = { Frame.lineage = "lin"; stream = "s"; epoch = 1L; lsn = 7L }

let test_provenance_is_integrity_protected () =
  let f =
    Frame.make ~lineage:"lin" ~stream:"s" ~epoch:1L ~lsn:8L ~prev_key_lsn:None ~rev:1L
      ~commit_ts_ms:1L ~valid_from_ms:1L ~entity_type:"note" ~key:"n" ~schema:"note@1"
      ~author:"agent-a" ~basis:[ basis_cursor ] ~prev_frame_crc:0l "body"
  in
  let back = ok (Frame.decode_record (Frame.encode_record f)) in
  check (back = f) "current frame must round-trip with provenance";
  check (Frame.verify ~expected_prev_crc:0l back) "current frame must verify";
  let forged = { back with author = "agent-b" } in
  check (not (Frame.verify ~expected_prev_crc:0l forged))
    "changing the author without re-framing must fail verification";
  let rebased = { back with basis = [ { basis_cursor with lsn = 9L } ] } in
  check (not (Frame.verify ~expected_prev_crc:0l rebased))
    "changing the declared basis must fail verification";
  Printf.printf "  [PASS] schema, author and basis are covered by frame integrity\n"

let input ?(schema = "note@1") ?(author = "agent-a") ?(basis = []) ?(kind = Frame.Live)
    ?(valid_from_ms = 100L) ?valid_to_ms ?(refs = []) request_id key payload :
    Disk_store.append_input =
  {
    request_id;
    commit_ts_ms = 1L;
    valid_from_ms;
    valid_to_ms;
    entity_type = "note";
    key;
    kind;
    schema;
    author;
    basis;
    refs;
    payload; expected_rev = None; expected_lsn = None;
  }

let rejected = function Disk_store.Rejected _ -> true | _ -> false

let committed = function
  | Disk_store.Committed r -> r
  | Disk_store.Rejected m -> failwith ("rejected: " ^ m)
  | Disk_store.Unresolved { reason; _ } -> failwith ("unresolved: " ^ reason)

let test_store_requires_and_binds_provenance () =
  let dir = temp_dir "prov" in
  let s = ok (Disk_store.open_store ~dir ~stream:"s" ()) in
  check (rejected (Disk_store.append s (input ~schema:"" "r0" "k" "x")))
    "append without schema must be rejected";
  check (rejected (Disk_store.append s (input ~author:"" "r0" "k" "x")))
    "append without author must be rejected";
  check
    (rejected (Disk_store.append s (input ~basis:[ { basis_cursor with stream = "" } ] "r0" "k" "x")))
    "basis cursor without a stream must be rejected";
  check ((Disk_store.stats s).committed_lsn = 0L) "rejected appends must not write";
  let first = committed (Disk_store.append s (input ~basis:[ basis_cursor ] "r1" "k" "x")) in
  let again = committed (Disk_store.append s (input ~basis:[ basis_cursor ] "r1" "k" "x")) in
  check (again.deduplicated && again.lsn = first.lsn) "identical retry must deduplicate";
  check
    (rejected (Disk_store.append s (input ~author:"agent-b" ~basis:[ basis_cursor ] "r1" "k" "x")))
    "retry under another author must conflict";
  check (rejected (Disk_store.append s (input ~schema:"note@2" ~basis:[ basis_cursor ] "r1" "k" "x")))
    "retry under another schema must conflict";
  check (rejected (Disk_store.append s (input "r1" "k" "x")))
    "retry with a different basis must conflict";
  Disk_store.close s;
  let s = ok (Disk_store.open_store ~dir ~stream:"s" ()) in
  (match Disk_store.committed_frames s with
  | [ f ] ->
      check (f.schema = "note@1" && f.author = "agent-a" && f.basis = [ basis_cursor ])
        "provenance must survive reopen"
  | _ -> failwith "expected exactly one committed frame after reopen");
  check
    (rejected (Disk_store.append s (input ~author:"agent-b" ~basis:[ basis_cursor ] "r1" "k" "x")))
    "recovered retry identity must still bind the author";
  Disk_store.close s;
  Printf.printf "  [PASS] store requires provenance and binds it into retry identity\n"

let frame ~stream ~lsn ?(refs = []) ?(valid_from_ms = 100L) key payload =
  Frame.make ~lineage:"lin" ~stream ~epoch:1L ~lsn ~prev_key_lsn:None ~rev:lsn
    ~commit_ts_ms:lsn ~valid_from_ms ~entity_type:"note" ~key ~schema:"note@1" ~author:"a"
    ~refs ~prev_frame_crc:0l payload

let test_reconstruction_is_stream_scoped () =
  let a = frame ~stream:"a" ~lsn:1L "x" "1" and b = frame ~stream:"b" ~lsn:1L "y" "2" in
  check
    (raises_invalid (fun () -> Reconstruct.reconstruct_at_time ~known_at:1L ~valid_at:200L [ a; b ]))
    "frames from two streams must be refused, not merged under one LSN";
  check
    (raises_invalid (fun () ->
         Reconstruct.reconstruct_at_time ~scope:("lin", "b") ~known_at:1L ~valid_at:200L [ a ]))
    "frames outside the requested scope must be refused";
  let empty = Reconstruct.reconstruct_at_time ~scope:("lin", "a") ~known_at:0L ~valid_at:0L [] in
  check (empty.lineage = "lin" && empty.stream = "a") "scope names an empty stream";
  let cites =
    frame ~stream:"a" ~lsn:2L "z" "3"
      ~refs:
        [
          { Frame.edge_kind = "cites"; target_stream = "b"; target_type = "note"; target_key = "y"; target_rev = Some 1L };
        ]
  in
  let snap = Reconstruct.reconstruct_at_time ~known_at:2L ~valid_at:200L [ a; cites ] in
  (match snap.ref_observations with
  | [ o ] -> check (o.status = Reconstruct.Outside_coverage) "cross-stream target must be outside coverage"
  | _ -> failwith "expected one observation for the cross-stream reference");
  Printf.printf "  [PASS] reconstruction covers one stream and reports what it cannot see\n"

let test_read_basis_reproduces_the_writers_view () =
  let dir = temp_dir "basis" in
  let s = ok (Disk_store.open_store ~dir ~stream:"mem" ()) in
  let obs = committed (Disk_store.append s (input "o1" "obs" "seen-first")) in
  let unseen = committed (Disk_store.append s (input "o2" "other" "arrived-while-thinking")) in
  let st = Disk_store.stats s in
  let basis = [ { Frame.lineage = st.lineage; stream = st.stream; epoch = st.epoch; lsn = obs.lsn } ] in
  let decision = committed (Disk_store.append s (input ~basis "d1" "plan" "act")) in
  let frames = Disk_store.committed_frames s in
  let d = List.find (fun (f : Frame.t) -> f.lsn = decision.lsn) frames in
  let at_basis =
    match d.basis with
    | [ c ] -> Reconstruct.reconstruct_at_time ~known_at:c.lsn ~valid_at:Int64.max_int frames
    | _ -> failwith "decision must keep its declared basis"
  in
  let at_commit =
    Reconstruct.reconstruct_at_time ~known_at:(Int64.pred decision.lsn) ~valid_at:Int64.max_int frames
  in
  let has key (snap : Reconstruct.snapshot) =
    Option.is_some (Reconstruct.find_row ~entity_type:"note" ~key snap)
  in
  check (has "obs" at_basis && not (has "other" at_basis))
    "the writer's view excludes what was committed after its basis";
  check (has "other" at_commit && unseen.lsn < decision.lsn)
    "the commit position alone would overstate what the writer had read";
  Disk_store.close s;
  Printf.printf "  [PASS] declared read basis reproduces the writer's view, not its commit view\n"

let test_projector_version_is_bound_to_code () =
  let v = Reconstruct.projector_version in
  let prefix = "reconstruct.v2+" in
  let n = String.length prefix in
  check (String.length v = n + 16 && String.sub v 0 n = prefix)
    "projector version must carry a 16-hex digest of projector sources";
  check (v <> "reconstruct.v1") "the old free-form label must not be produced";
  let snap = Reconstruct.reconstruct_at_time ~scope:("l", "s") ~known_at:0L ~valid_at:0L [] in
  let relabelled = { snap with projector_version = "reconstruct.v1" } in
  check
    (Reconstruct.recompute_hash ~retraction_policy:Reconstruct.Reappear_earlier relabelled
    <> snap.canonical_hash)
    "a snapshot relabelled with another version must not keep its hash";
  Printf.printf "  [PASS] projector version is derived from projector sources\n"

let () =
  Printf.printf "UFS-PROV-1 / UFS-TIME-1 provenance and scoping\n";
  test_legacy_frames_remain_readable ();
  test_provenance_is_integrity_protected ();
  test_store_requires_and_binds_provenance ();
  test_reconstruction_is_stream_scoped ();
  test_read_basis_reproduces_the_writers_view ();
  test_projector_version_is_bound_to_code ()
