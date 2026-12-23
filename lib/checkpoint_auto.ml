(* Background periodic checkpoint saver and bounded pruner for Disk_store. *)

type t = {
  stop_flag : bool Atomic.t;
  joined : bool Atomic.t;
  saved : int Atomic.t;
  thread : Thread.t option;
}

let latest_checkpoint_lsn ~dir =
  try
    List.fold_left
      (fun acc (c : Checkpoint.checkpoint) -> max acc c.cursor_lsn)
      0L (Checkpoint.list ~dir)
  with _ -> 0L

let sleep_interruptible stop_flag delay_s =
  let deadline = Unix.gettimeofday () +. delay_s in
  let rec wait () =
    if Atomic.get stop_flag then ()
    else
      let rem = deadline -. Unix.gettimeofday () in
      if rem <= 0.0 then ()
      else (
        Thread.delay (min rem 0.02);
        wait ())
  in
  wait ()

let start ~dir ~every_lsn ?(keep = 3) ?(poll_ms = 200) ~with_store () : t =
  let stop_flag = Atomic.make false in
  let joined = Atomic.make false in
  let saved = Atomic.make 0 in
  if every_lsn <= 0L then
    { stop_flag; joined; saved; thread = None }
  else
    let keep = max 1 keep in
    let poll_s = float_of_int (max 1 poll_ms) /. 1000.0 in
    let last_saved = ref (latest_checkpoint_lsn ~dir) in
    let tick () =
      try
        with_store (fun store ->
            if not (Atomic.get stop_flag) then
              let committed = (Disk_store.stats store).committed_lsn in
              if committed > !last_saved && Int64.sub committed !last_saved >= every_lsn then
                match Checkpoint.save ~dir store with
                | Ok ckpt ->
                    last_saved := max !last_saved ckpt.cursor_lsn;
                    Atomic.incr saved;
                    ignore (Checkpoint.prune ~dir ~keep)
                | Error _ -> ())
      with _ -> ()
    in
    let th =
      Thread.create
        (fun () ->
          let rec loop () =
            if not (Atomic.get stop_flag) then (
              tick ();
              sleep_interruptible stop_flag poll_s;
              loop ())
          in
          loop ())
        ()
    in
    { stop_flag; joined; saved; thread = Some th }

let stop t =
  Atomic.set t.stop_flag true;
  match t.thread with
  | None -> ()
  | Some th ->
      if Atomic.compare_and_set t.joined false true then
        try Thread.join th with _ -> ()

let saved_count t = Atomic.get t.saved
