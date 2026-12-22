(* Canonical binary checkpoint codec with CRC32C integrity trailer. *)

type checkpoint = {
  lineage : string;
  stream : string;
  cursor_lsn : int64;
  projector_version : string;
  valid_at : int64 option;
  retraction_policy : Reconstruct.retraction_policy;
  canonical_hash : string;
  rows : Reconstruct.rel_row list;
}

let magic = "RCLC\000\002\000\000"
let ( let* ) = Result.bind

let put_u8 buf v = Buffer.add_char buf (Char.chr (v land 0xFF))
let put_i32_be buf v = Buffer.add_int32_be buf v
let put_i64_be buf v = Buffer.add_int64_be buf v

let put_u32_len buf n =
  if n < 0 || Int64.of_int n > 0xFFFFFFFFL then
    invalid_arg (Printf.sprintf "Checkpoint: length out of u32 range: %d" n);
  Buffer.add_int32_be buf (Int32.of_int n)

let put_string buf s =
  put_u32_len buf (String.length s);
  Buffer.add_string buf s

let put_opt_i64 buf = function
  | None -> put_u8 buf 0
  | Some v ->
      put_u8 buf 1;
      put_i64_be buf v

let put_policy buf = function
  | Reconstruct.Reappear_earlier -> put_u8 buf 0
  | Reconstruct.Suppress -> put_u8 buf 1

let put_kind buf = function
  | Frame.Live -> put_u8 buf 0
  | Frame.Tombstone -> put_u8 buf 1
  | Frame.Retract target_lsn ->
      put_u8 buf 2;
      put_i64_be buf target_lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      put_u8 buf 3;
      put_i64_be buf (Int64.of_int size);
      put_string buf digest_hex;
      put_string buf reason

let put_ref_edge buf (e : Frame.ref_edge) =
  put_string buf e.edge_kind;
  put_string buf e.target_stream;
  put_string buf e.target_type;
  put_string buf e.target_key;
  put_opt_i64 buf e.target_rev

let put_refs buf (refs : Frame.ref_edge list) =
  put_u32_len buf (List.length refs);
  List.iter (put_ref_edge buf) refs

let put_cursor buf (c : Frame.cursor) =
  put_string buf c.lineage;
  put_string buf c.stream;
  put_i64_be buf c.epoch;
  put_i64_be buf c.lsn

let put_row buf (r : Reconstruct.rel_row) =
  put_string buf r.stream;
  put_string buf r.entity_type;
  put_string buf r.key;
  put_i64_be buf r.epoch;
  put_i64_be buf r.rev;
  put_i64_be buf r.lsn;
  put_i64_be buf r.valid_from_ms;
  put_opt_i64 buf r.valid_to_ms;
  put_kind buf r.kind;
  put_string buf r.schema;
  put_string buf r.author;
  put_u32_len buf (List.length r.basis);
  List.iter (put_cursor buf) r.basis;
  put_string buf r.payload;
  put_refs buf r.refs

let encode (c : checkpoint) : string =
  let buf = Buffer.create 512 in
  Buffer.add_string buf magic;
  put_string buf c.lineage;
  put_string buf c.stream;
  put_i64_be buf c.cursor_lsn;
  put_string buf c.projector_version;
  put_opt_i64 buf c.valid_at;
  put_policy buf c.retraction_policy;
  put_string buf c.canonical_hash;
  put_u32_len buf (List.length c.rows);
  List.iter (put_row buf) c.rows;
  let body = Buffer.contents buf in
  put_i32_be buf (Crc.crc32c body);
  Buffer.contents buf

type reader = { data : string; len : int; mutable pos : int }

let read_bytes_exact r n =
  if n < 0 || n > r.len - r.pos then
    Error (Printf.sprintf "truncated checkpoint: needed %d bytes at offset %d (len %d)" n r.pos r.len)
  else
    let s = String.sub r.data r.pos n in
    r.pos <- r.pos + n;
    Ok s

let read_u8 r =
  if r.pos >= r.len then Error (Printf.sprintf "truncated checkpoint: needed 1 byte at offset %d" r.pos)
  else (
    let b = Char.code r.data.[r.pos] in
    r.pos <- r.pos + 1;
    Ok b)

let read_i32_be r =
  if 4 > r.len - r.pos then Error (Printf.sprintf "truncated checkpoint: needed 4 bytes at offset %d" r.pos)
  else (
    let v = String.get_int32_be r.data r.pos in
    r.pos <- r.pos + 4;
    Ok v)

let read_i64_be r =
  if 8 > r.len - r.pos then Error (Printf.sprintf "truncated checkpoint: needed 8 bytes at offset %d" r.pos)
  else (
    let v = String.get_int64_be r.data r.pos in
    r.pos <- r.pos + 8;
    Ok v)

let read_u32_len r =
  let* raw = read_i32_be r in
  match Int32.unsigned_to_int raw with
  | None -> Error "checkpoint u32 length overflows platform int"
  | Some n -> if n < 0 then Error "negative checkpoint length" else Ok n

let read_string r =
  let* n = read_u32_len r in
  read_bytes_exact r n

let read_opt_i64 r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok None
  | 1 ->
      let* v = read_i64_be r in
      Ok (Some v)
  | _ -> Error (Printf.sprintf "invalid option tag %d" tag)

let read_policy r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Reconstruct.Reappear_earlier
  | 1 -> Ok Reconstruct.Suppress
  | _ -> Error (Printf.sprintf "invalid retraction_policy tag %d" tag)

let read_kind r =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Frame.Live
  | 1 -> Ok Frame.Tombstone
  | 2 ->
      let* target_lsn = read_i64_be r in
      Ok (Frame.Retract target_lsn)
  | 3 ->
      let* size64 = read_i64_be r in
      if size64 < 0L || size64 > Int64.of_int max_int then
        Error (Printf.sprintf "invalid omitted size %Ld" size64)
      else
        let* digest_hex = read_string r in
        let* reason = read_string r in
        Ok (Frame.Omitted { size = Int64.to_int size64; digest_hex; reason })
  | _ -> Error (Printf.sprintf "invalid kind tag %d" tag)

let read_ref_edge r =
  let* edge_kind = read_string r in
  let* target_stream = read_string r in
  let* target_type = read_string r in
  let* target_key = read_string r in
  let* target_rev = read_opt_i64 r in
  Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }

let read_list_checked r ~min_elem_bytes read_one label =
  let* count = read_u32_len r in
  if count > (r.len - r.pos) / min_elem_bytes then
    Error (Printf.sprintf "invalid %s count %d for remaining %d bytes" label count (r.len - r.pos))
  else
    let rec loop acc rem =
      if rem = 0 then Ok (List.rev acc)
      else
        let* item = read_one r in
        loop (item :: acc) (rem - 1)
    in
    loop [] count

let read_cursor r : (Frame.cursor, string) result =
  let* lineage = read_string r in
  let* stream = read_string r in
  let* epoch = read_i64_be r in
  let* lsn = read_i64_be r in
  Ok { Frame.lineage; stream; epoch; lsn }

let read_row r =
  let* stream = read_string r in
  let* entity_type = read_string r in
  let* key = read_string r in
  let* epoch = read_i64_be r in
  let* rev = read_i64_be r in
  let* lsn = read_i64_be r in
  let* valid_from_ms = read_i64_be r in
  let* valid_to_ms = read_opt_i64 r in
  let* kind = read_kind r in
  let* schema = read_string r in
  let* author = read_string r in
  let* basis = read_list_checked r ~min_elem_bytes:24 read_cursor "basis" in
  let* payload = read_string r in
  let* refs = read_list_checked r ~min_elem_bytes:17 read_ref_edge "ref" in
  Ok
    {
      Reconstruct.stream;
      entity_type;
      key;
      epoch;
      rev;
      lsn;
      valid_from_ms;
      valid_to_ms;
      kind;
      schema;
      author;
      basis;
      payload;
      refs;
    }

let decode (raw : string) : (checkpoint, string) result =
  let total_len = String.length raw in
  if total_len < String.length magic + 4 then
    Error (Printf.sprintf "checkpoint too short (%d bytes)" total_len)
  else
    let body_len = total_len - 4 in
    let body = String.sub raw 0 body_len in
    let stored_crc = String.get_int32_be raw body_len in
    let computed_crc = Crc.crc32c body in
    if stored_crc <> computed_crc then
      Error (Printf.sprintf "checkpoint CRC32C mismatch: stored=%08lx computed=%08lx" stored_crc computed_crc)
    else
      let r = { data = body; len = body_len; pos = 0 } in
      let* hdr = read_bytes_exact r (String.length magic) in
      if hdr <> magic then Error "invalid checkpoint magic or unsupported version"
      else
        let* lineage = read_string r in
        let* stream = read_string r in
        let* cursor_lsn = read_i64_be r in
        let* projector_version = read_string r in
        let* valid_at = read_opt_i64 r in
        let* retraction_policy = read_policy r in
        let* canonical_hash = read_string r in
        let* rows = read_list_checked r ~min_elem_bytes:54 read_row "row" in
        if r.pos <> r.len then
          Error (Printf.sprintf "trailing bytes in checkpoint: %d unread" (r.len - r.pos))
        else
          Ok
            {
              lineage;
              stream;
              cursor_lsn;
              projector_version;
              valid_at;
              retraction_policy;
              canonical_hash;
              rows;
            }
