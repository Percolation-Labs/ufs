(* Real durable TCP storage peer and wire client (UFS-DURABLE-1 / UFS-COMMIT-1). *)

type fence_state = {
  fenced_epoch : int64;
  current_epoch : int64;
  lac : int64;
  sealed_up_to_lsn : int64;
  sealed_digest : string option;
}

type peer_addr = {
  peer_id : string;
  host : string;
  port : int;
}

type peer_error =
  | Fenced of { fenced_epoch : int64; got_epoch : int64; reason : string }
  | Rejected of string
  | Unresolved of string
  | Transport_error of string

type pong = {
  peer_id : string;
  lineage : string;
  epoch : int64;
  committed_lsn : int64;
  durable_lsn : int64;
  fenced_epoch : int64;
  sealed_up_to_lsn : int64;
  sealed_digest : string option;
}

type append_ack = {
  lsn : int64;
  rev : int64;
  epoch : int64;
  deduplicated : bool;
}

type fence_ack = {
  fenced_epoch : int64;
  highest_lsn : int64;
}

type seal_ack = {
  epoch : int64;
  sealed_up_to_lsn : int64;
  digest_hex : string;
}

type fetch_result = {
  up_to_lsn : int64;
  digest_hex : string;
  frames : Frame.t list;
}

type quorum_result = {
  lsn : int64;
  epoch : int64;
  acks : (string * append_ack) list;
  failures : (string * peer_error) list;
}

let string_of_peer_error = function
  | Fenced { fenced_epoch; got_epoch; reason } ->
      Printf.sprintf "fenced(fenced_epoch=%Ld,got=%Ld): %s" fenced_epoch
        got_epoch reason
  | Rejected msg -> "rejected: " ^ msg
  | Unresolved msg -> "unresolved: " ^ msg
  | Transport_error msg -> "transport_error: " ^ msg

(* --- Low-level EINTR-safe POSIX I/O helpers --- *)

let rec write_all_bytes (fd : Unix.file_descr) (buf : bytes) (ofs : int)
    (len : int) : unit =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all_bytes fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all_bytes fd buf ofs len

let rec write_all_string (fd : Unix.file_descr) (s : string) (ofs : int)
    (len : int) : unit =
  if len > 0 then
    match Unix.write_substring fd s ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all_string fd s (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all_string fd s ofs len

let read_exact_fd (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int)
    : bool =
  let rec loop pos rem =
    if rem = 0 then true
    else
      match Unix.read fd buf pos rem with
      | 0 -> false
      | n -> loop (pos + n) (rem - n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos rem
  in
  loop ofs len

let rec fsync_fd (fd : Unix.file_descr) : unit =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let fsync_dir (dir : string) : unit =
  let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
    (fun () -> fsync_fd fd)

(* --- Binary encoding & decoding primitives --- *)

let ( let* ) = Result.bind

let put_u8 buf v = Buffer.add_char buf (Char.chr (v land 0xFF))
let put_i32_be buf v = Buffer.add_int32_be buf v
let put_i64_be buf v = Buffer.add_int64_be buf v

let put_string buf s =
  put_i32_be buf (Int32.of_int (String.length s));
  Buffer.add_string buf s

let put_opt_string buf = function
  | None -> put_u8 buf 0
  | Some s ->
      put_u8 buf 1;
      put_string buf s

type reader = {
  data : string;
  len : int;
  mutable pos : int;
}

let make_reader data = { data; len = String.length data; pos = 0 }

let read_u8 r =
  if r.pos >= r.len then Error "truncated binary message (u8)"
  else
    let v = Char.code r.data.[r.pos] in
    r.pos <- r.pos + 1;
    Ok v

let read_i32_be r =
  if 4 > r.len - r.pos then Error "truncated binary message (i32)"
  else
    let v = String.get_int32_be r.data r.pos in
    r.pos <- r.pos + 4;
    Ok v

let read_i64_be r =
  if 8 > r.len - r.pos then Error "truncated binary message (i64)"
  else
    let v = String.get_int64_be r.data r.pos in
    r.pos <- r.pos + 8;
    Ok v

let read_len r =
  let* raw = read_i32_be r in
  match Int32.unsigned_to_int raw with
  | None -> Error "binary length overflows platform int"
  | Some n when n < 0 -> Error "negative binary length"
  | Some n -> Ok n

let read_string r =
  let* n = read_len r in
  if n > r.len - r.pos then
    Error
      (Printf.sprintf "truncated string: needed %d bytes, have %d" n
         (r.len - r.pos))
  else
    let s = String.sub r.data r.pos n in
    r.pos <- r.pos + n;
    Ok s

let read_opt_string r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok None
  | 1 ->
      let* s = read_string r in
      Ok (Some s)
  | _ -> Error (Printf.sprintf "invalid option tag %d" tag)

let ensure_eof r =
  if r.pos = r.len then Ok ()
  else Error (Printf.sprintf "trailing %d unread bytes" (r.len - r.pos))

(* --- Canonical prefix BLAKE2B-256 digest --- *)

let canonical_frame_digest_material (prev_crc : int32) (f : Frame.t) :
    string * int32 =
  let norm =
    Frame.make ~lineage:"" ~stream:f.Frame.stream ~epoch:0L ~lsn:f.Frame.lsn
      ~request_id:f.Frame.request_id ~prev_key_lsn:f.Frame.prev_key_lsn
      ~rev:f.Frame.rev ~commit_ts_ms:f.Frame.commit_ts_ms
      ~valid_from_ms:f.Frame.valid_from_ms ?valid_to_ms:f.Frame.valid_to_ms
      ~entity_type:f.Frame.entity_type ~key:f.Frame.key ~kind:f.Frame.kind
      ~schema:f.Frame.schema ~author:f.Frame.author ~basis:f.Frame.basis
      ~refs:f.Frame.refs ~prev_frame_crc:prev_crc f.Frame.payload
  in
  (Frame.digest_material norm, norm.Frame.chain_crc)

let compute_prefix_digest (frames : Frame.t list) : string =
  let rec loop prev_crc acc = function
    | [] -> Crc.blake2b_256_hex (List.rev acc)
    | f :: rest ->
        let mat, next_crc = canonical_frame_digest_material prev_crc f in
        loop next_crc (mat :: acc) rest
  in
  loop 0l [] frames

(* --- Atomic persisted fence.rcl codec --- *)

let fence_filename = "fence.rcl"
let fence_tmp_filename = "fence.rcl.tmp"
let fence_magic = "RCLFNC\x00\x01"

let encode_fence_state (st : fence_state) : bytes =
  let buf = Buffer.create 128 in
  Buffer.add_string buf fence_magic;
  put_i64_be buf st.fenced_epoch;
  put_i64_be buf st.current_epoch;
  put_i64_be buf st.lac;
  put_i64_be buf st.sealed_up_to_lsn;
  put_opt_string buf st.sealed_digest;
  let body = Buffer.contents buf in
  let crc = Crc.crc32c body in
  put_i32_be buf crc;
  Bytes.of_string (Buffer.contents buf)

let decode_fence_state (raw : string) : (fence_state, string) result =
  let total = String.length raw in
  if total < 8 + 32 + 1 + 4 then Error "fence.rcl truncated"
  else
    let magic = String.sub raw 0 8 in
    if not (String.equal magic fence_magic) then Error "fence.rcl invalid magic"
    else
      let body_len = total - 4 in
      let stored_crc = String.get_int32_be raw body_len in
      let computed_crc = Crc.crc32c (String.sub raw 0 body_len) in
      if stored_crc <> computed_crc then Error "fence.rcl CRC32C mismatch"
      else
        let r = make_reader (String.sub raw 8 (body_len - 8)) in
        let* fenced_epoch = read_i64_be r in
        let* current_epoch = read_i64_be r in
        let* lac = read_i64_be r in
        let* sealed_up_to_lsn = read_i64_be r in
        let* sealed_digest = read_opt_string r in
        let* () = ensure_eof r in
        if
          fenced_epoch < 0L || current_epoch < 0L || lac < 0L
          || sealed_up_to_lsn < 0L
        then Error "fence.rcl negative counter"
        else
          Ok
            {
              fenced_epoch;
              current_epoch;
              lac;
              sealed_up_to_lsn;
              sealed_digest;
            }

let save_fence_state ~dir (st : fence_state) : (unit, string) result =
  let path = Filename.concat dir fence_filename in
  let tmp_path = Filename.concat dir fence_tmp_filename in
  try
    let data = encode_fence_state st in
    let fd =
      Unix.openfile tmp_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
    in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        write_all_bytes fd data 0 (Bytes.length data);
        fsync_fd fd);
    Unix.rename tmp_path path;
    fsync_dir dir;
    Ok ()
  with Unix.Unix_error (err, fn, _) ->
    (try Unix.unlink tmp_path with Unix.Unix_error _ -> ());
    Error (Printf.sprintf "save_fence_state(%s): %s" fn (Unix.error_message err))

let load_fence_state ~dir : (fence_state option, string) result =
  let path = Filename.concat dir fence_filename in
  if not (Sys.file_exists path) then Ok None
  else
    try
      let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () ->
          let size = (Unix.fstat fd).Unix.st_size in
          if size > 1024 * 1024 then Error "fence.rcl unexpectedly large"
          else
            let buf = Bytes.create size in
            if not (read_exact_fd fd buf 0 size) then
              Error "fence.rcl short read"
            else
              match decode_fence_state (Bytes.unsafe_to_string buf) with
              | Ok st -> Ok (Some st)
              | Error e -> Error e)
    with Unix.Unix_error (err, fn, _) ->
      Error
        (Printf.sprintf "load_fence_state(%s): %s" fn (Unix.error_message err))

(* --- Wire Protocol (RCLP\x01 + 4-byte length + tagged op + payload + CRC32C) --- *)

let wire_magic = "RCLP\x01"
let wire_magic_len = 5
let max_wire_body = 32 * 1024 * 1024

(* Request op tags *)
let tag_req_ping = 0x01
let tag_req_append = 0x02
let tag_req_read = 0x03
let tag_req_get_key = 0x04
let tag_req_fence = 0x05
let tag_req_seal = 0x06
let tag_req_fetch_committed = 0x07

(* Response op tags *)
let tag_resp_pong = 0x81
let tag_resp_append_ok = 0x82
let tag_resp_read_ok = 0x83
let tag_resp_get_key_ok = 0x84
let tag_resp_fence_ok = 0x85
let tag_resp_seal_ok = 0x86
let tag_resp_fetch_ok = 0x87
let tag_resp_err_fenced = 0xE0
let tag_resp_err_rejected = 0xE1
let tag_resp_err_unresolved = 0xE2

let send_packet (fd : Unix.file_descr) (tag : int) (payload : string) : unit =
  let body_len = 1 + String.length payload in
  let buf = Buffer.create (wire_magic_len + 4 + body_len + 4) in
  Buffer.add_string buf wire_magic;
  put_i32_be buf (Int32.of_int body_len);
  put_u8 buf tag;
  Buffer.add_string buf payload;
  let frame_without_crc = Buffer.contents buf in
  let crc = Crc.crc32c frame_without_crc in
  put_i32_be buf crc;
  let wire = Buffer.contents buf in
  write_all_string fd wire 0 (String.length wire)

type recv_outcome =
  | Packet of int * string
  | Eof
  | Wire_error of string

let recv_packet (fd : Unix.file_descr) : recv_outcome =
  let hdr = Bytes.create (wire_magic_len + 4) in
  let rec read_first () =
    match Unix.read fd hdr 0 1 with
    | 0 -> `Eof
    | 1 -> `Got_first
    | _ -> `Got_first
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_first ()
  in
  match read_first () with
  | `Eof -> Eof
  | `Got_first ->
      if not (read_exact_fd fd hdr 1 (wire_magic_len + 3)) then
        Wire_error "truncated packet header"
      else
        let magic = Bytes.sub_string hdr 0 wire_magic_len in
        if not (String.equal magic wire_magic) then
          Wire_error "invalid wire protocol magic"
        else
          let raw_len = Bytes.get_int32_be hdr wire_magic_len in
          match Int32.unsigned_to_int raw_len with
          | None -> Wire_error "wire body length overflow"
          | Some body_len when body_len < 1 || body_len > max_wire_body ->
              Wire_error
                (Printf.sprintf "invalid wire body length: %d" body_len)
          | Some body_len ->
              let body_and_crc = Bytes.create (body_len + 4) in
              if not (read_exact_fd fd body_and_crc 0 (body_len + 4)) then
                Wire_error "truncated wire packet body"
              else
                let crc_input =
                  Bytes.create (wire_magic_len + 4 + body_len)
                in
                Bytes.blit hdr 0 crc_input 0 (wire_magic_len + 4);
                Bytes.blit body_and_crc 0 crc_input (wire_magic_len + 4)
                  body_len;
                let stored_crc = Bytes.get_int32_be body_and_crc body_len in
                let computed_crc =
                  Crc.crc32c (Bytes.unsafe_to_string crc_input)
                in
                if stored_crc <> computed_crc then
                  Wire_error "wire packet CRC32C mismatch"
                else
                  let tag = Char.code (Bytes.get body_and_crc 0) in
                  let payload =
                    Bytes.sub_string body_and_crc 1 (body_len - 1)
                  in
                  Packet (tag, payload)

let put_frame_list buf (frames : Frame.t list) =
  put_i32_be buf (Int32.of_int (List.length frames));
  List.iter (fun f -> put_string buf (Frame.encode_record f)) frames

let read_frame_list r =
  let* count = read_len r in
  if count > (r.len - r.pos) / 4 then Error "invalid frame list count"
  else
    let rec loop acc rem =
      if rem = 0 then Ok (List.rev acc)
      else
        let* raw = read_string r in
        let* f = Frame.decode_record raw in
        loop (f :: acc) (rem - 1)
    in
    loop [] count

(* --- Peer Server State & Operations --- *)

type peer_server = {
  peer_id : string;
  dir : string;
  store : Disk_store.t;
  mutable fence : fence_state;
  committed_keydir : (string, Frame.t) Hashtbl.t;
  mutable indexed_lac : int64;
}

let effective_committed_lsn (ps : peer_server) : int64 =
  let durable = (Disk_store.stats ps.store).Disk_store.committed_lsn in
  let frontier = Int64.max ps.fence.lac ps.fence.sealed_up_to_lsn in
  Int64.min frontier durable

let sync_committed_keydir (ps : peer_server) : unit =
  let target = effective_committed_lsn ps in
  if target > ps.indexed_lac then (
    let cap =
      Int.max 1 ((Disk_store.stats ps.store).Disk_store.record_count + 1)
    in
    let frames =
      Disk_store.replay ps.store ~after_lsn:ps.indexed_lac ~limit:cap
    in
    let stream = (Disk_store.stats ps.store).Disk_store.stream in
    List.iter
      (fun (f : Frame.t) ->
        if f.Frame.lsn <= target then (
          let ck =
            Frame.composite_key ~stream ~entity_type:f.Frame.entity_type
              ~key:f.Frame.key
          in
          Hashtbl.replace ps.committed_keydir ck f;
          ps.indexed_lac <- f.Frame.lsn))
      frames)

let persist_fence (ps : peer_server) (next_fence : fence_state) :
    (unit, string) result =
  match save_fence_state ~dir:ps.dir next_fence with
  | Error _ as e -> e
  | Ok () ->
      ps.fence <- next_fence;
      sync_committed_keydir ps;
      Ok ()

let payload_digest_of_frame (f : Frame.t) : string =
  Frame.payload_digest ~valid_from_ms:f.Frame.valid_from_ms
    ~valid_to_ms:f.Frame.valid_to_ms ~entity_type:f.Frame.entity_type
    ~key:f.Frame.key ~kind:f.Frame.kind ~schema:f.Frame.schema ~author:f.Frame.author
    ~basis:f.Frame.basis ~refs:f.Frame.refs ~payload:f.Frame.payload

let find_frame_by_lsn (store : Disk_store.t) (lsn : int64) : Frame.t option =
  if lsn <= 0L then None
  else
    match Disk_store.replay store ~after_lsn:(Int64.pred lsn) ~limit:1 with
    | [ f ] when f.Frame.lsn = lsn -> Some f
    | _ -> None

let handle_ping (ps : peer_server) : int * string =
  let st = Disk_store.stats ps.store in
  let committed = effective_committed_lsn ps in
  let buf = Buffer.create 128 in
  put_string buf ps.peer_id;
  put_string buf st.Disk_store.lineage;
  put_i64_be buf ps.fence.current_epoch;
  put_i64_be buf committed;
  put_i64_be buf st.Disk_store.committed_lsn;
  put_i64_be buf ps.fence.fenced_epoch;
  put_i64_be buf ps.fence.sealed_up_to_lsn;
  put_opt_string buf ps.fence.sealed_digest;
  (tag_resp_pong, Buffer.contents buf)

let encode_err_fenced ~fenced_epoch ~got_epoch ~reason : int * string =
  let buf = Buffer.create 64 in
  put_i64_be buf fenced_epoch;
  put_i64_be buf got_epoch;
  put_string buf reason;
  (tag_resp_err_fenced, Buffer.contents buf)

let encode_err_rejected reason : int * string =
  let buf = Buffer.create 64 in
  put_string buf reason;
  (tag_resp_err_rejected, Buffer.contents buf)

let encode_err_unresolved reason : int * string =
  let buf = Buffer.create 64 in
  put_string buf reason;
  (tag_resp_err_unresolved, Buffer.contents buf)

let handle_append (ps : peer_server) (payload : string) : int * string =
  let r = make_reader payload in
  let decoded =
    let* epoch = read_i64_be r in
    let* lac = read_i64_be r in
    let* frame_bytes = read_string r in
    let* () = ensure_eof r in
    let* frame = Frame.decode_record frame_bytes in
    Ok (epoch, lac, frame)
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed append: " ^ msg)
  | Ok (epoch, lac, frame) -> (
      (* Enforce persisted fencing BEFORE touching Disk_store! *)
      if epoch <= 0L then encode_err_rejected "epoch must be positive"
      else if ps.fence.fenced_epoch > 0L && epoch <= ps.fence.fenced_epoch then
        encode_err_fenced ~fenced_epoch:ps.fence.fenced_epoch ~got_epoch:epoch
          ~reason:
            (Printf.sprintf "peer %s fenced at epoch %Ld" ps.peer_id
               ps.fence.fenced_epoch)
      else if epoch < ps.fence.current_epoch then
        encode_err_fenced ~fenced_epoch:ps.fence.current_epoch ~got_epoch:epoch
          ~reason:
            (Printf.sprintf "peer %s already at higher epoch %Ld" ps.peer_id
               ps.fence.current_epoch)
      else
        let st = Disk_store.stats ps.store in
        let durable_lsn = st.Disk_store.committed_lsn in
        let expected_next = Int64.succ durable_lsn in
        let advance_state_after_append ~new_durable_lsn =
          let next_epoch = Int64.max ps.fence.current_epoch epoch in
          let clamped_lac =
            if lac <= 0L then ps.fence.lac
            else Int64.max ps.fence.lac (Int64.min lac new_durable_lsn)
          in
          if
            next_epoch <> ps.fence.current_epoch || clamped_lac <> ps.fence.lac
          then
            persist_fence ps
              { ps.fence with current_epoch = next_epoch; lac = clamped_lac }
          else Ok ()
        in
        let encode_ack ~lsn ~rev ~deduplicated =
          let buf = Buffer.create 32 in
          put_i64_be buf lsn;
          put_i64_be buf rev;
          put_i64_be buf epoch;
          put_u8 buf (if deduplicated then 1 else 0);
          (tag_resp_append_ok, Buffer.contents buf)
        in
        if frame.Frame.lsn > 0L && frame.Frame.lsn > expected_next then
          encode_err_rejected
            (Printf.sprintf "out-of-order lsn: expected %Ld, got %Ld"
               expected_next frame.Frame.lsn)
        else if
          frame.Frame.lsn > 0L && frame.Frame.lsn <= durable_lsn
          && frame.Frame.request_id = ""
        then
          match find_frame_by_lsn ps.store frame.Frame.lsn with
          | Some existing
            when String.equal
                   (payload_digest_of_frame existing)
                   (payload_digest_of_frame frame) -> (
              match advance_state_after_append ~new_durable_lsn:durable_lsn with
              | Ok () ->
                  encode_ack ~lsn:existing.Frame.lsn ~rev:existing.Frame.rev
                    ~deduplicated:true
              | Error msg -> encode_err_unresolved msg)
          | _ ->
              encode_err_rejected
                (Printf.sprintf "lsn %Ld already occupied with conflicting data"
                   frame.Frame.lsn)
        else
          let inp : Disk_store.append_input =
            {
              request_id = frame.Frame.request_id;
              commit_ts_ms = frame.Frame.commit_ts_ms;
              valid_from_ms = frame.Frame.valid_from_ms;
              valid_to_ms = frame.Frame.valid_to_ms;
              entity_type = frame.Frame.entity_type;
              key = frame.Frame.key;
              kind = frame.Frame.kind;
              schema = frame.Frame.schema;
              author = frame.Frame.author;
              basis = frame.Frame.basis;
              refs = frame.Frame.refs;
              payload = frame.Frame.payload;
            }
          in
          match Disk_store.append ps.store inp with
          | Disk_store.Committed rcpt -> (
              let new_durable =
                (Disk_store.stats ps.store).Disk_store.committed_lsn
              in
              match advance_state_after_append ~new_durable_lsn:new_durable with
              | Ok () ->
                  encode_ack ~lsn:rcpt.Disk_store.lsn ~rev:rcpt.Disk_store.rev
                    ~deduplicated:rcpt.Disk_store.deduplicated
              | Error msg -> encode_err_unresolved msg)
          | Disk_store.Rejected reason -> encode_err_rejected reason
          | Disk_store.Unresolved { reason; _ } -> encode_err_unresolved reason)

let handle_read (ps : peer_server) (payload : string) : int * string =
  let r = make_reader payload in
  let decoded =
    let* from_lsn = read_i64_be r in
    let* raw_limit = read_i32_be r in
    let* () = ensure_eof r in
    Ok (from_lsn, Int32.to_int raw_limit)
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed read: " ^ msg)
  | Ok (from_lsn, limit) ->
      let committed = effective_committed_lsn ps in
      let frames =
        if limit <= 0 || committed <= 0L || from_lsn > committed then []
        else
          let after_lsn =
            if from_lsn <= 1L then 0L else Int64.pred from_lsn
          in
          let safe_limit =
            let rc = (Disk_store.stats ps.store).Disk_store.record_count in
            Int.min limit (Int.max 1 rc)
          in
          Disk_store.replay ps.store ~after_lsn ~limit:safe_limit
          |> List.filter (fun (f : Frame.t) -> f.Frame.lsn <= committed)
      in
      let buf = Buffer.create 256 in
      put_i64_be buf committed;
      put_frame_list buf frames;
      (tag_resp_read_ok, Buffer.contents buf)

let handle_get_key (ps : peer_server) (payload : string) : int * string =
  let r = make_reader payload in
  let decoded =
    let* entity_type = read_string r in
    let* key = read_string r in
    let* () = ensure_eof r in
    Ok (entity_type, key)
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed get_key: " ^ msg)
  | Ok (entity_type, key) ->
      sync_committed_keydir ps;
      let stream = (Disk_store.stats ps.store).Disk_store.stream in
      let ck = Frame.composite_key ~stream ~entity_type ~key in
      let found = Hashtbl.find_opt ps.committed_keydir ck in
      let buf = Buffer.create 128 in
      (match found with
      | None -> put_u8 buf 0
      | Some f ->
          put_u8 buf 1;
          put_string buf (Frame.encode_record f));
      (tag_resp_get_key_ok, Buffer.contents buf)

let handle_fence (ps : peer_server) (payload : string) : int * string =
  let r = make_reader payload in
  let decoded =
    let* epoch = read_i64_be r in
    let* () = ensure_eof r in
    Ok epoch
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed fence: " ^ msg)
  | Ok epoch -> (
      if epoch <= 0L then encode_err_rejected "fence epoch must be positive"
      else
        let next_fenced = Int64.max ps.fence.fenced_epoch epoch in
        let next_current = Int64.max ps.fence.current_epoch next_fenced in
        match
          persist_fence ps
            {
              ps.fence with
              fenced_epoch = next_fenced;
              current_epoch = next_current;
            }
        with
        | Error msg -> encode_err_unresolved msg
        | Ok () ->
            let highest_lsn =
              (Disk_store.stats ps.store).Disk_store.committed_lsn
            in
            let buf = Buffer.create 16 in
            put_i64_be buf next_fenced;
            put_i64_be buf highest_lsn;
            (tag_resp_fence_ok, Buffer.contents buf))

let handle_seal (ps : peer_server) (payload : string) : int * string =
  let r = make_reader payload in
  let decoded =
    let* epoch = read_i64_be r in
    let* committed_lsn = read_i64_be r in
    let* () = ensure_eof r in
    Ok (epoch, committed_lsn)
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed seal: " ^ msg)
  | Ok (epoch, committed_lsn) -> (
      if epoch < ps.fence.fenced_epoch then
        encode_err_fenced ~fenced_epoch:ps.fence.fenced_epoch ~got_epoch:epoch
          ~reason:
            (Printf.sprintf "seal epoch %Ld < fenced_epoch %Ld" epoch
               ps.fence.fenced_epoch)
      else if committed_lsn < 0L then
        encode_err_rejected "committed_lsn must be non-negative"
      else if committed_lsn < ps.fence.sealed_up_to_lsn then
        encode_err_rejected
          (Printf.sprintf
             "cannot shrink sealed frontier from %Ld to %Ld"
             ps.fence.sealed_up_to_lsn committed_lsn)
      else
        let durable_lsn =
          (Disk_store.stats ps.store).Disk_store.committed_lsn
        in
        if committed_lsn > durable_lsn then
          encode_err_rejected
            (Printf.sprintf
               "seal committed_lsn %Ld exceeds durable lsn %Ld"
               committed_lsn durable_lsn)
        else
          let prefix =
            if committed_lsn = 0L then []
            else
              Disk_store.committed_frames ps.store
              |> List.filter (fun (f : Frame.t) -> f.Frame.lsn <= committed_lsn)
          in
          let digest_hex = compute_prefix_digest prefix in
          let next_lac = Int64.max ps.fence.lac committed_lsn in
          let next_epoch = Int64.max ps.fence.current_epoch epoch in
          match
            persist_fence ps
              {
                ps.fence with
                current_epoch = next_epoch;
                lac = next_lac;
                sealed_up_to_lsn = committed_lsn;
                sealed_digest = Some digest_hex;
              }
          with
          | Error msg -> encode_err_unresolved msg
          | Ok () ->
              let buf = Buffer.create 96 in
              put_i64_be buf epoch;
              put_i64_be buf committed_lsn;
              put_string buf digest_hex;
              (tag_resp_seal_ok, Buffer.contents buf))

let handle_fetch_committed (ps : peer_server) (payload : string) : int * string
    =
  let r = make_reader payload in
  let decoded =
    let* up_to_lsn = read_i64_be r in
    let* () = ensure_eof r in
    Ok up_to_lsn
  in
  match decoded with
  | Error msg -> encode_err_rejected ("malformed fetch_committed: " ^ msg)
  | Ok up_to_lsn ->
      let committed = effective_committed_lsn ps in
      if up_to_lsn < 0L then
        encode_err_rejected "up_to_lsn must be non-negative"
      else if up_to_lsn > committed then
        encode_err_rejected
          (Printf.sprintf
             "fetch_committed up_to_lsn %Ld exceeds committed frontier %Ld"
             up_to_lsn committed)
      else
        let prefix =
          if up_to_lsn = 0L then []
          else
            Disk_store.committed_frames ps.store
            |> List.filter (fun (f : Frame.t) -> f.Frame.lsn <= up_to_lsn)
        in
        let digest_hex = compute_prefix_digest prefix in
        let buf = Buffer.create 512 in
        put_i64_be buf up_to_lsn;
        put_string buf digest_hex;
        put_frame_list buf prefix;
        (tag_resp_fetch_ok, Buffer.contents buf)

let dispatch_request (ps : peer_server) (tag : int) (payload : string) :
    int * string =
  if tag = tag_req_ping then handle_ping ps
  else if tag = tag_req_append then handle_append ps payload
  else if tag = tag_req_read then handle_read ps payload
  else if tag = tag_req_get_key then handle_get_key ps payload
  else if tag = tag_req_fence then handle_fence ps payload
  else if tag = tag_req_seal then handle_seal ps payload
  else if tag = tag_req_fetch_committed then handle_fetch_committed ps payload
  else encode_err_rejected (Printf.sprintf "unknown op tag 0x%02x" tag)

let close_quietly fd =
  (try Unix.shutdown fd Unix.SHUTDOWN_ALL with Unix.Unix_error _ -> ());
  try Unix.close fd with Unix.Unix_error _ -> ()

let handle_client_conn (ps : peer_server) (client_fd : Unix.file_descr) : unit =
  Fun.protect
    ~finally:(fun () -> close_quietly client_fd)
    (fun () ->
      (try Unix.setsockopt client_fd Unix.TCP_NODELAY true
       with Unix.Unix_error _ -> ());
      (try Unix.setsockopt_float client_fd Unix.SO_RCVTIMEO 10.0
       with Unix.Unix_error _ -> ());
      (try Unix.setsockopt_float client_fd Unix.SO_SNDTIMEO 10.0
       with Unix.Unix_error _ -> ());
      let rec loop () =
        match recv_packet client_fd with
        | Eof -> ()
        | Wire_error msg ->
            let rtag, rpayload = encode_err_rejected msg in
            (try send_packet client_fd rtag rpayload
             with Unix.Unix_error _ -> ())
        | Packet (tag, payload) ->
            let rtag, rpayload =
              try dispatch_request ps tag payload
              with exn -> encode_err_unresolved (Printexc.to_string exn)
            in
            send_packet client_fd rtag rpayload;
            loop ()
      in
      try loop ()
      with Unix.Unix_error
             ( ( Unix.EPIPE | Unix.ECONNRESET | Unix.EAGAIN | Unix.EWOULDBLOCK
               | Unix.ETIMEDOUT ),
               _,
               _ ) ->
        ())

let serve ~peer_id ~dir ~port ?(host = "127.0.0.1") ?(stream = "uf.events")
    ?max_bytes ?(stop = ref false) ?on_ready () : (unit, string) result =
  match Disk_store.open_store ~dir ?max_bytes ~stream () with
  | Error msg -> Error ("Disk_store.open_store: " ^ msg)
  | Ok store ->
      Fun.protect
        ~finally:(fun () -> Disk_store.close store)
        (fun () ->
          match load_fence_state ~dir with
          | Error msg -> Error msg
          | Ok loaded -> (
              let st = Disk_store.stats store in
              let init_fence =
                match loaded with
                | Some f -> f
                | None ->
                    {
                      fenced_epoch = 0L;
                      current_epoch = st.Disk_store.epoch;
                      lac = st.Disk_store.committed_lsn;
                      sealed_up_to_lsn = 0L;
                      sealed_digest = None;
                    }
              in
              let persist_res =
                match loaded with
                | Some _ -> Ok ()
                | None -> save_fence_state ~dir init_fence
              in
              match persist_res with
              | Error msg -> Error msg
              | Ok () -> (
                  let ps =
                    {
                      peer_id;
                      dir;
                      store;
                      fence = init_fence;
                      committed_keydir = Hashtbl.create 128;
                      indexed_lac = 0L;
                    }
                  in
                  sync_committed_keydir ps;
                  try
                    let addr = Unix.inet_addr_of_string host in
                    let server_fd =
                      Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0
                    in
                    Fun.protect
                      ~finally:(fun () ->
                        try Unix.close server_fd with Unix.Unix_error _ -> ())
                      (fun () ->
                        Unix.setsockopt server_fd Unix.SO_REUSEADDR true;
                        Unix.bind server_fd (Unix.ADDR_INET (addr, port));
                        Unix.listen server_fd 128;
                        let bound_port =
                          match Unix.getsockname server_fd with
                          | Unix.ADDR_INET (_, p) -> p
                          | Unix.ADDR_UNIX _ -> port
                        in
                        (match on_ready with
                        | Some f -> f bound_port
                        | None -> ());
                        let rec accept_loop () =
                          if !stop then ()
                          else
                            match Unix.select [ server_fd ] [] [] 0.1 with
                            | [], _, _ -> accept_loop ()
                            | _ :: _, _, _ -> (
                                match Unix.accept server_fd with
                                | client_fd, _ ->
                                    handle_client_conn ps client_fd;
                                    accept_loop ()
                                | exception
                                    Unix.Unix_error
                                      ( ( Unix.EINTR | Unix.EAGAIN
                                        | Unix.EWOULDBLOCK | Unix.ECONNABORTED
                                        ),
                                        _,
                                        _ ) ->
                                    accept_loop ())
                            | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                                accept_loop ()
                        in
                        accept_loop ();
                        Ok ())
                  with Unix.Unix_error (err, fn, _) ->
                    Error
                      (Printf.sprintf "serve(%s): %s" fn
                         (Unix.error_message err)))))

(* --- TCP Wire Client --- *)

module Client = struct
  let decode_error_packet tag payload : peer_error =
    let r = make_reader payload in
    if tag = tag_resp_err_fenced then
      match
        let* fenced_epoch = read_i64_be r in
        let* got_epoch = read_i64_be r in
        let* reason = read_string r in
        Ok (fenced_epoch, got_epoch, reason)
      with
      | Ok (fenced_epoch, got_epoch, reason) ->
          Fenced { fenced_epoch; got_epoch; reason }
      | Error msg -> Transport_error ("malformed fenced error: " ^ msg)
    else if tag = tag_resp_err_rejected then
      match read_string r with
      | Ok reason -> Rejected reason
      | Error msg -> Transport_error ("malformed rejected error: " ^ msg)
    else if tag = tag_resp_err_unresolved then
      match read_string r with
      | Ok reason -> Unresolved reason
      | Error msg -> Transport_error ("malformed unresolved error: " ^ msg)
    else
      Transport_error (Printf.sprintf "unexpected response tag 0x%02x" tag)

  let rpc ?(timeout_s = 3.0) ~host ~port ~tag ~payload ~expected_tag ~decode ()
      : ('a, peer_error) result =
    try
      let addr = Unix.inet_addr_of_string host in
      let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Fun.protect
        ~finally:(fun () -> close_quietly sock)
        (fun () ->
          (try Unix.setsockopt sock Unix.TCP_NODELAY true
           with Unix.Unix_error _ -> ());
          (try Unix.setsockopt_float sock Unix.SO_RCVTIMEO timeout_s
           with Unix.Unix_error _ -> ());
          (try Unix.setsockopt_float sock Unix.SO_SNDTIMEO timeout_s
           with Unix.Unix_error _ -> ());
          Unix.connect sock (Unix.ADDR_INET (addr, port));
          send_packet sock tag payload;
          match recv_packet sock with
          | Eof -> Error (Transport_error "unexpected EOF from peer")
          | Wire_error msg -> Error (Transport_error msg)
          | Packet (rtag, rpayload) when rtag = expected_tag -> (
              match decode rpayload with
              | Ok v -> Ok v
              | Error msg -> Error (Transport_error msg))
          | Packet (rtag, rpayload) -> Error (decode_error_packet rtag rpayload))
    with
    | Unix.Unix_error (err, fn, _) ->
        Error
          (Transport_error
             (Printf.sprintf "%s(%s:%d): %s" fn host port
                (Unix.error_message err)))
    | Failure msg -> Error (Transport_error msg)

  let ping ?timeout_s ~host ~port () : (pong, peer_error) result =
    rpc ?timeout_s ~host ~port ~tag:tag_req_ping ~payload:""
      ~expected_tag:tag_resp_pong ~decode:(fun data ->
        let r = make_reader data in
        let* peer_id = read_string r in
        let* lineage = read_string r in
        let* epoch = read_i64_be r in
        let* committed_lsn = read_i64_be r in
        let* durable_lsn = read_i64_be r in
        let* fenced_epoch = read_i64_be r in
        let* sealed_up_to_lsn = read_i64_be r in
        let* sealed_digest = read_opt_string r in
        let* () = ensure_eof r in
        Ok
          {
            peer_id;
            lineage;
            epoch;
            committed_lsn;
            durable_lsn;
            fenced_epoch;
            sealed_up_to_lsn;
            sealed_digest;
          })
      ()

  let append ?timeout_s ~host ~port ~epoch ~lac (frame : Frame.t) :
      (append_ack, peer_error) result =
    let buf = Buffer.create 256 in
    put_i64_be buf epoch;
    put_i64_be buf lac;
    put_string buf (Frame.encode_record frame);
    rpc ?timeout_s ~host ~port ~tag:tag_req_append
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_append_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* lsn = read_i64_be r in
        let* rev = read_i64_be r in
        let* ack_epoch = read_i64_be r in
        let* dedup_u8 = read_u8 r in
        let* () = ensure_eof r in
        Ok
          {
            lsn;
            rev;
            epoch = ack_epoch;
            deduplicated = dedup_u8 <> 0;
          })
      ()

  let read ?timeout_s ~host ~port ~from_lsn ~limit () :
      (int64 * Frame.t list, peer_error) result =
    let buf = Buffer.create 16 in
    put_i64_be buf from_lsn;
    put_i32_be buf (Int32.of_int limit);
    rpc ?timeout_s ~host ~port ~tag:tag_req_read
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_read_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* committed_lsn = read_i64_be r in
        let* frames = read_frame_list r in
        let* () = ensure_eof r in
        Ok (committed_lsn, frames))
      ()

  let get_key ?timeout_s ~host ~port ~entity_type ~key () :
      (Frame.t option, peer_error) result =
    let buf = Buffer.create 64 in
    put_string buf entity_type;
    put_string buf key;
    rpc ?timeout_s ~host ~port ~tag:tag_req_get_key
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_get_key_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* present = read_u8 r in
        match present with
        | 0 ->
            let* () = ensure_eof r in
            Ok None
        | 1 ->
            let* raw = read_string r in
            let* () = ensure_eof r in
            let* f = Frame.decode_record raw in
            Ok (Some f)
        | _ -> Error "invalid get_key presence tag")
      ()

  let fence ?timeout_s ~host ~port ~epoch () : (fence_ack, peer_error) result =
    let buf = Buffer.create 8 in
    put_i64_be buf epoch;
    rpc ?timeout_s ~host ~port ~tag:tag_req_fence
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_fence_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* fenced_epoch = read_i64_be r in
        let* highest_lsn = read_i64_be r in
        let* () = ensure_eof r in
        Ok { fenced_epoch; highest_lsn })
      ()

  let seal ?timeout_s ~host ~port ~epoch ~committed_lsn () :
      (seal_ack, peer_error) result =
    let buf = Buffer.create 16 in
    put_i64_be buf epoch;
    put_i64_be buf committed_lsn;
    rpc ?timeout_s ~host ~port ~tag:tag_req_seal
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_seal_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* ack_epoch = read_i64_be r in
        let* sealed_up_to_lsn = read_i64_be r in
        let* digest_hex = read_string r in
        let* () = ensure_eof r in
        Ok { epoch = ack_epoch; sealed_up_to_lsn; digest_hex })
      ()

  let fetch_committed ?timeout_s ~host ~port ~up_to_lsn () :
      (fetch_result, peer_error) result =
    let buf = Buffer.create 8 in
    put_i64_be buf up_to_lsn;
    rpc ?timeout_s ~host ~port ~tag:tag_req_fetch_committed
      ~payload:(Buffer.contents buf) ~expected_tag:tag_resp_fetch_ok
      ~decode:(fun data ->
        let r = make_reader data in
        let* resp_lsn = read_i64_be r in
        let* digest_hex = read_string r in
        let* frames = read_frame_list r in
        let* () = ensure_eof r in
        Ok { up_to_lsn = resp_lsn; digest_hex; frames })
      ()

  let quorum_failure acks failures qa =
    match List.find_map (fun (_, e) -> match e with Fenced _ -> Some e | _ -> None) failures with
    | Some error -> Some error
    | None when List.length acks >= qa -> None
    | None when acks = [] && failures <> [] &&
        List.for_all (fun (_, e) -> match e with Rejected _ -> true | _ -> false) failures ->
        Some (snd (List.hd failures))
    | None -> Some (Unresolved (Printf.sprintf "quorum shortfall: got %d/%d acks" (List.length acks) qa))

  let quorum_append ?timeout_s ~(peers : peer_addr list) ~qa ~epoch ~lac
      (frame : Frame.t) =
    let n = List.length peers in
    let distinct key = List.length (List.sort_uniq compare (List.map key peers)) = n in
    if not (distinct (fun p -> p.peer_id)) || not (distinct (fun p -> (p.host, p.port))) then
      Error (Rejected "duplicate peer identity or endpoint", [])
    else if frame.lsn <= 0L || epoch <= 0L || qa <= 0 || qa > n then
      Error (Rejected "invalid quorum, LSN or epoch", [])
    else
      let send p =
        let* identity = ping ?timeout_s ~host:p.host ~port:p.port () in
        if identity.peer_id <> p.peer_id then Error (Rejected "peer identity mismatch")
        else if identity.fenced_epoch >= epoch || identity.epoch > epoch then
          Error (Fenced { fenced_epoch = Int64.max identity.fenced_epoch identity.epoch;
                          got_epoch = epoch; reason = "peer reports a fence" })
        else
          let* ack = append ?timeout_s ~host:p.host ~port:p.port ~epoch ~lac frame in
          if ack.lsn = frame.lsn && ack.epoch = epoch && ack.rev = frame.rev then Ok ack
          else Error (Unresolved "acknowledgement does not match requested LSN, epoch and revision")
      in
      let acks, failures = List.fold_left (fun (acks, failures) p ->
        match send p with
        | Ok ack -> ((p.peer_id, ack) :: acks, failures)
        | Error err -> (acks, (p.peer_id, err) :: failures)) ([], []) peers in
      let acks = List.rev acks and failures = List.rev failures in
      match quorum_failure acks failures qa with
      | Some error -> Error (error, failures)
      | None -> Ok { lsn = frame.lsn; epoch; acks; failures }
end
