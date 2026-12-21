type t = {
  store : Disk_store.t;
  index : Secondary_index.t;
  mutable cursor : int64;
}

let create ?fields store =
  { store; index = Secondary_index.create ?fields (); cursor = 0L }

let refresh t =
  let frontier = (Disk_store.stats t.store).committed_lsn in
  if frontier < t.cursor then failwith "secondary index frontier regressed";
  let rec consume count =
    if t.cursor = frontier then count
    else
      let frames = Disk_store.replay t.store ~after_lsn:t.cursor ~limit:1024 in
      if frames = [] then
        failwith "secondary index replay ended before frontier";
      let count =
        List.fold_left
          (fun count (f : Frame.t) ->
            if f.lsn > frontier then
              failwith "secondary index replay exceeded frontier"
            else (
              if f.lsn <> Int64.succ t.cursor then
                failwith "secondary index replay is not contiguous";
              Secondary_index.index_frame t.index f;
              t.cursor <- f.lsn;
              count + 1))
          count frames
      in
      consume count
  in
  consume 0

let index t =
  ignore (refresh t);
  t.index

let cursor t = t.cursor
