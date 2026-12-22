(* Framed CRC32C binary wire helpers for Raft peer TCP transport. *)

let magic = "RCFT\000\001"
let max_frame_bytes = 16 * 1024 * 1024

let tag_raft_msg = 1
let tag_snap_manifest_req = 2
let tag_snap_manifest_resp = 3
let tag_snap_chunk_req = 4
let tag_snap_chunk_resp = 5
let tag_forward_append_req = 6
let tag_forward_append_resp = 7

let rec write_all fd buf off len =
  if len <= 0 then ()
  else
    match Unix.write fd buf off len with
    | n when n > 0 -> write_all fd buf (off + n) (len - n)
    | _ -> failwith "short write on raft peer socket"
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf off len

let rec read_exact fd buf off len =
  if len <= 0 then true
  else
    match Unix.read fd buf off len with
    | 0 -> false
    | n -> read_exact fd buf (off + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_exact fd buf off len
    | exception Unix.Unix_error _ -> false

let rec wait_readable ~stop_flag fd =
  if !stop_flag then false
  else
    match Unix.select [ fd ] [] [] 0.25 with
    | [], _, _ -> wait_readable ~stop_flag fd
    | _ :: _, _, _ -> not !stop_flag
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait_readable ~stop_flag fd
    | exception Unix.Unix_error _ -> false

let write_frame fd ~tag payload =
  let len = String.length payload in
  if len > max_frame_bytes then invalid_arg "raft transport frame too large";
  let buf = Bytes.create (11 + len + 4) in
  Bytes.blit_string magic 0 buf 0 6;
  Bytes.set_uint8 buf 6 tag;
  Bytes.set_int32_be buf 7 (Int32.of_int len);
  Bytes.blit_string payload 0 buf 11 len;
  let crc = Crc.crc32c (Bytes.sub_string buf 0 (11 + len)) in
  Bytes.set_int32_be buf (11 + len) crc;
  write_all fd buf 0 (Bytes.length buf)

let read_frame fd =
  let hdr = Bytes.create 11 in
  if not (read_exact fd hdr 0 11) then Error "eof"
  else if Bytes.sub_string hdr 0 6 <> magic then Error "invalid raft transport magic"
  else
    let tag = Bytes.get_uint8 hdr 6 in
    let len = Int32.to_int (Bytes.get_int32_be hdr 7) in
    if len < 0 || len > max_frame_bytes then Error "invalid raft frame length"
    else
      let body = Bytes.create (len + 4) in
      if not (read_exact fd body 0 (len + 4)) then Error "truncated raft frame"
      else
        let payload = Bytes.sub_string body 0 len in
        let expected = Bytes.get_int32_be body len in
        let actual = Crc.crc32c (Bytes.to_string hdr ^ payload) in
        if expected <> actual then Error "raft frame crc mismatch"
        else Ok (tag, payload)

let put_u32 b v =
  let t = Bytes.create 4 in
  Bytes.set_int32_be t 0 (Int32.of_int v);
  Buffer.add_bytes b t

let put_u64 b v =
  let t = Bytes.create 8 in
  Bytes.set_int64_be t 0 v;
  Buffer.add_bytes b t

let put_s b s =
  put_u32 b (String.length s);
  Buffer.add_string b s

let encode_result_bytes = function
  | Ok s ->
      let b = Buffer.create (1 + String.length s) in
      Buffer.add_uint8 b 0;
      Buffer.add_string b s;
      Buffer.contents b
  | Error e ->
      let b = Buffer.create (1 + String.length e) in
      Buffer.add_uint8 b 1;
      Buffer.add_string b e;
      Buffer.contents b

let decode_result_bytes s =
  if String.length s < 1 then Error "empty response"
  else
    let rest = String.sub s 1 (String.length s - 1) in
    match Char.code s.[0] with
    | 0 -> Ok rest
    | 1 -> Error rest
    | _ -> Error "invalid response tag"

let encode_chunk_req ~segment ~offset ~length =
  let b = Buffer.create 12 in
  put_u32 b segment;
  put_u32 b offset;
  put_u32 b length;
  Buffer.contents b

let decode_chunk_req s =
  if String.length s <> 12 then Error "invalid chunk request"
  else
    let segment = Int32.to_int (String.get_int32_be s 0) in
    let offset = Int32.to_int (String.get_int32_be s 4) in
    let length = Int32.to_int (String.get_int32_be s 8) in
    Ok (segment, offset, length)

let encode_outcomes (xs : Disk_store.append_outcome list) =
  let b = Buffer.create 128 in
  put_u32 b (List.length xs);
  List.iter
    (function
      | Disk_store.Committed r ->
          Buffer.add_uint8 b 0;
          put_s b r.lineage;
          put_s b r.stream;
          put_u64 b r.epoch;
          put_u64 b r.lsn;
          put_u64 b r.rev;
          put_u64 b r.commit_ts_ms;
          Buffer.add_uint8 b (if r.deduplicated then 1 else 0)
      | Disk_store.Rejected msg ->
          Buffer.add_uint8 b 1;
          put_s b msg
      | Disk_store.Unresolved { request_id; reason } ->
          Buffer.add_uint8 b 2;
          put_s b request_id;
          put_s b reason)
    xs;
  Buffer.contents b

let decode_outcomes s =
  let pos = ref 0 in
  let get_u8 () =
    if !pos >= String.length s then failwith "truncated u8";
    let v = Char.code s.[!pos] in
    incr pos;
    v
  in
  let get_u32 () =
    if !pos + 4 > String.length s then failwith "truncated u32";
    let v = Int32.to_int (String.get_int32_be s !pos) in
    pos := !pos + 4;
    if v < 0 then failwith "negative u32";
    v
  in
  let get_u64 () =
    if !pos + 8 > String.length s then failwith "truncated u64";
    let v = String.get_int64_be s !pos in
    pos := !pos + 8;
    v
  in
  let get_s () =
    let n = get_u32 () in
    if !pos + n > String.length s then failwith "truncated string";
    let out = String.sub s !pos n in
    pos := !pos + n;
    out
  in
  try
    let n = get_u32 () in
    let xs =
      List.init n (fun _ ->
          match get_u8 () with
          | 0 ->
              let lineage = get_s () and stream = get_s () in
              let epoch = get_u64 () and lsn = get_u64 () and rev = get_u64 () in
              let commit_ts_ms = get_u64 () and deduplicated = get_u8 () = 1 in
              Disk_store.Committed { lineage; stream; epoch; lsn; rev; commit_ts_ms; deduplicated }
          | 1 -> Disk_store.Rejected (get_s ())
          | 2 ->
              let request_id = get_s () in
              Disk_store.Unresolved { request_id; reason = get_s () }
          | _ -> failwith "invalid outcome tag")
    in
    if !pos <> String.length s then Error "trailing bytes in outcomes" else Ok xs
  with Failure msg -> Error msg
