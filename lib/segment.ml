(* Append-only logical 64 MiB segment with Fence, Seal, bitemporal bounds, and digest verification. *)

type error =
  | Fenced of { segment_id : int64; segment_epoch : int64 }
  | Already_sealed of int64
  | Stale_epoch of { expected : int64; got : int64 }
  | Non_monotonic_lsn of { last_lsn : int64; got : int64 }
  | Corrupt_crc of int64
  | Digest_mismatch of { expected : string; actual : string }
  | Not_sealed of int64

type trailer = {
  first_lsn : int64;
  last_lsn : int64;
  min_valid_ms : int64;
  max_valid_ms : int64;
  record_count : int;
  digest_hex : string;
  key_latest : (string * (int64 * int64)) list;
}

type state =
  | Open
  | Fenced_state
  | Sealed of trailer

type t = {
  id : int64;
  stream : string;
  epoch : int64;
  mutable state : state;
  mutable frames_rev : Frame.t list;
  mutable last_lsn : int64;
  mutable last_crc : int32;
}

let create ~id ~stream ~epoch : t =
  {
    id;
    stream;
    epoch;
    state = Open;
    frames_rev = [];
    last_lsn = 0L;
    last_crc = 0l;
  }

let frames (s : t) : Frame.t list = List.rev s.frames_rev

let last_crc (s : t) : int32 = s.last_crc

let append (s : t) (frame : Frame.t) : (int64, error) result =
  match s.state with
  | Fenced_state -> Error (Fenced { segment_id = s.id; segment_epoch = s.epoch })
  | Sealed _ -> Error (Already_sealed s.id)
  | Open ->
      if frame.epoch <> s.epoch then
        Error (Stale_epoch { expected = s.epoch; got = frame.epoch })
      else if frame.lsn <= s.last_lsn then
        Error (Non_monotonic_lsn { last_lsn = s.last_lsn; got = frame.lsn })
      else if not (Frame.verify ~expected_prev_crc:s.last_crc frame) then
        Error (Corrupt_crc frame.lsn)
      else (
        s.frames_rev <- frame :: s.frames_rev;
        s.last_lsn <- frame.lsn;
        s.last_crc <- frame.chain_crc;
        Ok frame.lsn)

let fence (s : t) ~(epoch : int64) : (int64, error) result =
  if epoch < s.epoch then
    Error (Stale_epoch { expected = s.epoch; got = epoch })
  else (
    (match s.state with
    | Open -> s.state <- Fenced_state
    | Fenced_state | Sealed _ -> ());
    Ok s.last_lsn)

let compute_trailer (s : t) : trailer =
  let ordered = frames s in
  match ordered with
  | [] ->
      {
        first_lsn = 0L;
        last_lsn = 0L;
        min_valid_ms = Int64.max_int;
        max_valid_ms = Int64.min_int;
        record_count = 0;
        digest_hex = Crc.blake2b_256_hex [ Printf.sprintf "empty:%Ld:%s" s.id s.stream ];
        key_latest = [];
      }
  | first :: _ ->
      let min_v = ref first.valid_from_ms in
      let max_v = ref first.valid_from_ms in
      let key_tbl = Hashtbl.create 32 in
      let parts =
        List.map
          (fun (f : Frame.t) ->
            if f.valid_from_ms < !min_v then min_v := f.valid_from_ms;
            if f.valid_from_ms > !max_v then max_v := f.valid_from_ms;
            let ck = Frame.composite_key ~entity_type:f.entity_type ~key:f.key in
            Hashtbl.replace key_tbl ck (f.rev, f.lsn);
            Frame.digest_material f)
          ordered
      in
      let key_latest =
        Hashtbl.fold (fun k v acc -> (k, v) :: acc) key_tbl []
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      in
      {
        first_lsn = first.lsn;
        last_lsn = s.last_lsn;
        min_valid_ms = !min_v;
        max_valid_ms = !max_v;
        record_count = List.length ordered;
        digest_hex = Crc.blake2b_256_hex parts;
        key_latest;
      }

let seal (s : t) ~(epoch : int64) : (trailer, error) result =
  if epoch < s.epoch then
    Error (Stale_epoch { expected = s.epoch; got = epoch })
  else
    match s.state with
    | Sealed tr -> Ok tr
    | Open | Fenced_state ->
        let tr = compute_trailer s in
        s.state <- Sealed tr;
        Ok tr

let verify_chain (s : t) : bool =
  let rec loop prev = function
    | [] -> true
    | f :: rest -> Frame.verify ~expected_prev_crc:prev f && loop f.chain_crc rest
  in
  loop 0l (frames s)

let clone_sealed (s : t) : (t, error) result =
  match s.state with
  | Open | Fenced_state -> Error (Not_sealed s.id)
  | Sealed tr ->
      let copy =
        {
          id = s.id;
          stream = s.stream;
          epoch = s.epoch;
          state = Sealed tr;
          frames_rev = s.frames_rev;
          last_lsn = s.last_lsn;
          last_crc = s.last_crc;
        }
      in
      let recomputed = compute_trailer copy in
      if recomputed.digest_hex <> tr.digest_hex then
        Error (Digest_mismatch { expected = tr.digest_hex; actual = recomputed.digest_hex })
      else if not (verify_chain copy) then
        Error (Corrupt_crc s.last_lsn)
      else
        Ok copy

let may_overlap_bitemporal ~known_at ~valid_at (s : t) : bool =
  match s.state with
  | Open | Fenced_state -> true
  | Sealed tr ->
      tr.record_count > 0 && tr.first_lsn <= known_at && tr.min_valid_ms <= valid_at
