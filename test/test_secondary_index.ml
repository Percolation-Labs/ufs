open Recollect

let ok = function Ok x -> x | Error e -> failwith e

let append store id key kind payload =
  let input : Disk_store.append_input =
    {
      request_id = id;
      commit_ts_ms = 1L;
      valid_from_ms = 1L;
      valid_to_ms = None;
      entity_type = "task";
      key;
      kind;
      schema = "test.record@1";
      author = "test";
      basis = [];
      refs = [];
      payload; expected_rev = None; expected_lsn = None;
    }
  in
  match Disk_store.append store input with
  | Disk_store.Committed r -> r.lsn
  | _ -> failwith "append failed"

let parity store live =
  let fresh = Secondary_index.rebuild (Disk_store.committed_frames store) in
  let retained = Secondary_index_live.index live in
  List.iter
    (fun (field, value) ->
      let query = Secondary_index.query ~field ~value ~limit:max_int in
      assert (query fresh = query retained))
    [
      ("status", "open");
      ("status", "done");
      ("owner", "ada");
      ("kind", "live");
      ("entity_type", "task");
    ];
  assert (Secondary_index.stats fresh = Secondary_index.stats retained)

let bulk_boundary store live =
  let inputs =
    List.init 1025 (fun i ->
        let key = "bulk-" ^ string_of_int i in
        ({
           request_id = key;
           commit_ts_ms = 1L;
           valid_from_ms = 1L;
           valid_to_ms = None;
           entity_type = "task";
           key;
           kind = Frame.Live;
           schema = "test.record@1";
           author = "test";
           basis = [];
           refs = [];
           payload = "status=open"; expected_rev = None; expected_lsn = None;
         }
          : Disk_store.append_input))
  in
  let outcomes = Disk_store.append_batch store inputs in
  assert (
    List.for_all
      (function Disk_store.Committed _ -> true | _ -> false)
      outcomes);
  assert (Secondary_index_live.refresh live = 1025);
  assert (Secondary_index_live.refresh live = 0);
  parity store live

let exercise store =
  let live = Secondary_index_live.create store in
  assert (Secondary_index_live.refresh live = 0);
  let apply id key kind payload =
    let lsn = append store id key kind payload in
    assert (Secondary_index_live.refresh live = 1);
    assert (Secondary_index_live.cursor live = lsn);
    parity store live;
    assert (Secondary_index_live.refresh live = 0);
    lsn
  in
  let first = apply "a" "x" Frame.Live "status=open;owner=ada" in
  ignore (apply "b" "x" Frame.Live "{\"status\":\"done\"}");
  ignore (apply "c" "retract" (Frame.Retract first) "");
  ignore (apply "d" "x" Frame.Tombstone "");
  let latest = apply "e" "y" Frame.Live "status=open" in
  ignore (apply "f" "retract2" (Frame.Retract latest) "");
  ignore (apply "g" "y" Frame.Live "status=done");
  assert (append store "g" "y" Frame.Live "status=done" = 7L);
  assert (Secondary_index_live.refresh live = 0);
  let cold = Secondary_index_live.create store in
  assert (Secondary_index_live.refresh cold = 7);
  parity store cold;
  bulk_boundary store cold

let () =
  let dir = Filename.temp_file "ufs-live-index-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let store = ok (Disk_store.open_store ~dir ()) in
  Fun.protect
    ~finally:(fun () ->
      Disk_store.close store;
      Array.iter
        (fun name -> Unix.unlink (Filename.concat dir name))
        (Sys.readdir dir);
      Unix.rmdir dir)
    (fun () -> exercise store);
  print_endline
    "UFS-INDEX-LIVE-1 parity, delta counts and idempotent refresh passed"
