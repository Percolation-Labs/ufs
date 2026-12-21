(* Append-only logical segment with private mutable state, committed-tail sealing,
   conservative bitemporal bounds, and BLAKE2B-256 digest verification. *)

type error =
  | Fenced of { segment_id : int64; segment_epoch : int64 }
  | Already_sealed of int64
  | Stale_epoch of { expected : int64; got : int64 }
  | Non_monotonic_lsn of { last_lsn : int64; got : int64 }
  | Corrupt_crc of int64
  | Digest_mismatch of { expected : string; actual : string }
  | Not_sealed of int64
  | Stream_mismatch of { expected : string; got : string }

type trailer = {
  first_lsn : int64;
  last_lsn : int64;
  min_valid_ms : int64;
  max_valid_to_ms : int64 option;
  has_open_ended : bool;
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

let id (s : t) : int64 = s.id
let stream (s : t) : string = s.stream
let epoch (s : t) : int64 = s.epoch
let state (s : t) : state = s.state

let is_sealed (s : t) : bool =
  match s.state with Sealed _ -> true | Open | Fenced_state -> false

let trailer_opt (s : t) : trailer option =
  match s.state with Sealed tr -> Some tr | Open | Fenced_state -> None

let last_lsn (s : t) : int64 = s.last_lsn
let last_crc (s : t) : int32 = s.last_crc
let frames (s : t) : Frame.t list = List.rev s.frames_rev

let committed_frames (s : t) ~(up_to_lsn : int64) : Frame.t list =
  frames s |> List.filter (fun (f : Frame.t) -> f.lsn <= up_to_lsn)

let append (s : t) (frame : Frame.t) : (int64, error) result =
  match s.state with
  | Fenced_state -> Error (Fenced { segment_id = s.id; segment_epoch = s.epoch })
  | Sealed _ -> Error (Already_sealed s.id)
  | Open ->
      if frame.stream <> s.stream then
        Error (Stream_mismatch { expected = s.stream; got = frame.stream })
      else if frame.epoch <> s.epoch then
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

(* Conservative bitemporal trailer computation (UFS-VIEW-1):
   - Any open-ended frame sets has_open_ended = true and max_valid_to_ms = None.
   - Any Retract frame can affect earlier assertions at arbitrary valid_at, so it
     conservatively widens min_valid_ms to Int64.min_int and sets has_open_ended = true. *)
let compute_trailer (s : t) : trailer =
  let ordered = frames s in
  match ordered with
  | [] ->
      {
        first_lsn = 0L;
        last_lsn = 0L;
        min_valid_ms = Int64.max_int;
        max_valid_to_ms = None;
        has_open_ended = false;
        record_count = 0;
        digest_hex = Crc.blake2b_256_hex [ Printf.sprintf "empty:%Ld:%s" s.id s.stream ];
        key_latest = [];
      }
  | first :: _ ->
      let min_v = ref first.valid_from_ms in
      let max_to = ref None in
      let open_ended = ref false in
      let has_retract = ref false in
      let key_tbl = Hashtbl.create 32 in
      let parts =
        List.map
          (fun (f : Frame.t) ->
            if f.valid_from_ms < !min_v then min_v := f.valid_from_ms;
            (match f.kind with
            | Frame.Retract _ ->
                has_retract := true;
                open_ended := true
            | Frame.Live | Frame.Tombstone | Frame.Omitted _ -> ());
            (match f.valid_to_ms with
            | None -> open_ended := true
            | Some vt ->
                max_to :=
                  Some
                    (match !max_to with
                    | None -> vt
                    | Some cur -> Int64.max cur vt));
            let ck =
              Frame.composite_key ~stream:f.stream ~entity_type:f.entity_type ~key:f.key
            in
            Hashtbl.replace key_tbl ck (f.rev, f.lsn);
            Frame.digest_material f)
          ordered
      in
      let key_latest =
        Hashtbl.fold (fun k v acc -> (k, v) :: acc) key_tbl []
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      in
      let final_min_valid = if !has_retract then Int64.min_int else !min_v in
      let final_max_valid_to = if !open_ended then None else !max_to in
      {
        first_lsn = first.lsn;
        last_lsn = s.last_lsn;
        min_valid_ms = final_min_valid;
        max_valid_to_ms = final_max_valid_to;
        has_open_ended = !open_ended;
        record_count = List.length ordered;
        digest_hex = Crc.blake2b_256_hex parts;
        key_latest;
      }

(* Seal up to committed_lsn: trims any uncommitted tail frames (lsn > committed_lsn)
   before computing the trailer and digest, so sealing NEVER promotes uncommitted data. *)
let seal_up_to (s : t) ~(epoch : int64) ~(committed_lsn : int64) : (trailer, error) result =
  if epoch < s.epoch then
    Error (Stale_epoch { expected = s.epoch; got = epoch })
  else
    match s.state with
    | Sealed tr ->
        if tr.last_lsn <= committed_lsn then Ok tr
        else Error (Already_sealed s.id)
    | Open | Fenced_state ->
        let trimmed_rev =
          List.filter (fun (f : Frame.t) -> f.lsn <= committed_lsn) s.frames_rev
        in
        s.frames_rev <- trimmed_rev;
        (match trimmed_rev with
        | [] ->
            s.last_lsn <- 0L;
            s.last_crc <- 0l
        | head :: _ ->
            s.last_lsn <- head.lsn;
            s.last_crc <- head.chain_crc);
        let tr = compute_trailer s in
        s.state <- Sealed tr;
        Ok tr

let verify_chain (s : t) : bool =
  let rec loop prev = function
    | [] -> true
    | (f : Frame.t) :: rest -> Frame.verify ~expected_prev_crc:prev f && loop f.chain_crc rest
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

let snapshot_committed (s : t) ~(up_to_lsn : int64) : t =
  match s.state with
  | Sealed tr when tr.last_lsn <= up_to_lsn ->
      {
        id = s.id;
        stream = s.stream;
        epoch = s.epoch;
        state = Sealed tr;
        frames_rev = s.frames_rev;
        last_lsn = s.last_lsn;
        last_crc = s.last_crc;
      }
  | Open | Fenced_state | Sealed _ ->
      let trimmed_rev =
        List.filter (fun (f : Frame.t) -> f.lsn <= up_to_lsn) s.frames_rev
      in
      let last_lsn, last_crc =
        match trimmed_rev with
        | [] -> (0L, 0l)
        | head :: _ -> (head.lsn, head.chain_crc)
      in
      {
        id = s.id;
        stream = s.stream;
        epoch = s.epoch;
        state = Fenced_state;
        frames_rev = trimmed_rev;
        last_lsn;
        last_crc;
      }

let may_overlap_bitemporal ~known_at ~valid_at (s : t) : bool =
  match s.state with
  | Open | Fenced_state -> true
  | Sealed tr ->
      tr.record_count > 0
      && tr.first_lsn <= known_at
      && tr.min_valid_ms <= valid_at
      && (tr.has_open_ended
         ||
         match tr.max_valid_to_ms with
         | None -> true
         | Some hi -> valid_at < hi)

let string_of_error = function
  | Fenced { segment_id; segment_epoch } ->
      Printf.sprintf "fenced(seg=%Ld,epoch=%Ld)" segment_id segment_epoch
  | Already_sealed id -> Printf.sprintf "already_sealed:%Ld" id
  | Stale_epoch { expected; got } ->
      Printf.sprintf "stale_epoch(expected=%Ld,got=%Ld)" expected got
  | Non_monotonic_lsn { last_lsn; got } ->
      Printf.sprintf "non_monotonic_lsn(last=%Ld,got=%Ld)" last_lsn got
  | Corrupt_crc lsn -> Printf.sprintf "corrupt_crc:%Ld" lsn
  | Digest_mismatch { expected; actual } ->
      Printf.sprintf "digest_mismatch(expected=%s,actual=%s)" expected actual
  | Not_sealed id -> Printf.sprintf "not_sealed:%Ld" id
  | Stream_mismatch { expected; got } ->
      Printf.sprintf "stream_mismatch(expected=%s,got=%s)" expected got
