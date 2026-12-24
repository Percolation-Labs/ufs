(* Immutable bitemporal record frame with unambiguous canonical binary framing,
   chained CRCs and record provenance (UFS-PROV-1). *)

type cursor = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
}

type ref_edge = {
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  target_rev : int64 option;
}

type kind =
  | Live
  | Tombstone
  | Retract of int64
  | Omitted of { size : int; digest_hex : string; reason : string }

type format =
  | Legacy_v1
  | Current

type t = {
  format : format;
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  request_id : string;
  prev_key_lsn : int64 option;
  rev : int64;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : kind;
  schema : string;
  author : string;
  basis : cursor list;
  refs : ref_edge list;
  payload : string;
  header_crc : int32;
  payload_crc : int32;
  prev_frame_crc : int32;
  chain_crc : int32;
}

(* Canonical length-prefixed binary encoding primitives (big-endian). *)

let record_magic_v1 = "RCLF\x01"
let record_magic = "RCLF\x02"
let header_magic_v1 = "RCLH\x01"
let header_magic = "RCLH\x02"
let payload_magic = "RCLP\x02"

let put_u8 (buf : Buffer.t) (v : int) = Buffer.add_char buf (Char.chr (v land 0xFF))
let put_i32_be = Buffer.add_int32_be
let put_i64_be = Buffer.add_int64_be

let put_u32_len (buf : Buffer.t) (n : int) =
  if n < 0 || Int64.of_int n > 0xFFFFFFFFL then invalid_arg (Printf.sprintf "Frame: length out of u32 range: %d" n);
  Buffer.add_int32_be buf (Int32.of_int n)

let put_string buf s = put_u32_len buf (String.length s); Buffer.add_string buf s
let put_opt_i64 buf = function None -> put_u8 buf 0 | Some v -> put_u8 buf 1; put_i64_be buf v

let put_ref_edge buf (r : ref_edge) =
  put_string buf r.edge_kind; put_string buf r.target_stream;
  put_string buf r.target_type; put_string buf r.target_key; put_opt_i64 buf r.target_rev

let put_cursor buf (c : cursor) =
  put_string buf c.lineage; put_string buf c.stream; put_i64_be buf c.epoch; put_i64_be buf c.lsn

let put_basis buf basis = put_u32_len buf (List.length basis); List.iter (put_cursor buf) basis

let put_provenance buf format ~schema ~author ~basis =
  match format with Legacy_v1 -> () | Current -> put_string buf schema; put_string buf author; put_basis buf basis

let put_refs buf refs = put_u32_len buf (List.length refs); List.iter (put_ref_edge buf) refs

let put_kind buf = function
  | Live -> put_u8 buf 0
  | Tombstone -> put_u8 buf 1
  | Retract target_lsn -> put_u8 buf 2; put_i64_be buf target_lsn
  | Omitted { size; digest_hex; reason } ->
      put_u8 buf 3; put_i64_be buf (Int64.of_int size); put_string buf digest_hex; put_string buf reason

type reader = { data : string; len : int; mutable pos : int }
let make_reader data = { data; len = String.length data; pos = 0 }
let ( let* ) = Result.bind

let read_bytes_exact r n =
  if n < 0 || n > r.len - r.pos then Error (Printf.sprintf "truncated frame: needed %d bytes at offset %d (len %d)" n r.pos r.len)
  else let s = String.sub r.data r.pos n in r.pos <- r.pos + n; Ok s

let read_u8 r =
  if r.pos >= r.len then Error (Printf.sprintf "truncated frame: needed 1 byte at offset %d" r.pos)
  else let b = Char.code r.data.[r.pos] in r.pos <- r.pos + 1; Ok b

let read_i32_be r =
  if 4 > r.len - r.pos then Error (Printf.sprintf "truncated frame: needed 4 bytes at offset %d" r.pos)
  else let v = String.get_int32_be r.data r.pos in r.pos <- r.pos + 4; Ok v

let read_i64_be r =
  if 8 > r.len - r.pos then Error (Printf.sprintf "truncated frame: needed 8 bytes at offset %d" r.pos)
  else let v = String.get_int64_be r.data r.pos in r.pos <- r.pos + 8; Ok v

let read_u32_len r =
  let* raw = read_i32_be r in
  match Int32.unsigned_to_int raw with
  | None -> Error "u32 length overflows platform int"
  | Some n -> if n < 0 then Error "negative decoded length" else Ok n

let read_string r = let* n = read_u32_len r in read_bytes_exact r n
let read_opt_i64 r =
  let* tag = read_u8 r in
  match tag with 0 -> Ok None | 1 -> let* v = read_i64_be r in Ok (Some v) | _ -> Error (Printf.sprintf "invalid option tag %d" tag)

let read_ref_edge (r : reader) : (ref_edge, string) result =
  let* edge_kind = read_string r in
  let* target_stream = read_string r in
  let* target_type = read_string r in
  let* target_key = read_string r in
  let* target_rev = read_opt_i64 r in
  Ok { edge_kind; target_stream; target_type; target_key; target_rev }

let read_refs (r : reader) : (ref_edge list, string) result =
  let* count = read_u32_len r in
  (* Guard against absurd allocation claims before looping: each ref_edge needs >= 17 bytes. *)
  if count > (r.len - r.pos) / 17 then
    Error (Printf.sprintf "invalid ref count %d for remaining %d bytes" count (r.len - r.pos))
  else
    let rec loop acc remaining =
      if remaining = 0 then Ok (List.rev acc)
      else
        let* edge = read_ref_edge r in
        loop (edge :: acc) (remaining - 1)
    in
    loop [] count

let read_cursor (r : reader) : (cursor, string) result =
  let* lineage = read_string r in
  let* stream = read_string r in
  let* epoch = read_i64_be r in
  let* lsn = read_i64_be r in
  Ok { lineage; stream; epoch; lsn }

let read_basis (r : reader) : (cursor list, string) result =
  let* count = read_u32_len r in
  (* Each cursor needs at least 24 bytes: two length prefixes and two i64s. *)
  if count > (r.len - r.pos) / 24 then
    Error (Printf.sprintf "invalid basis count %d for remaining %d bytes" count (r.len - r.pos))
  else
    let rec loop acc remaining =
      if remaining = 0 then Ok (List.rev acc)
      else
        let* c = read_cursor r in
        loop (c :: acc) (remaining - 1)
    in
    loop [] count

let read_provenance (r : reader) format =
  match format with
  | Legacy_v1 -> Ok ("", "", [])
  | Current ->
      let* schema = read_string r in
      let* author = read_string r in
      let* basis = read_basis r in
      Ok (schema, author, basis)

let read_kind (r : reader) : (kind, string) result =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Live
  | 1 -> Ok Tombstone
  | 2 ->
      let* target_lsn = read_i64_be r in
      Ok (Retract target_lsn)
  | 3 ->
      let* size64 = read_i64_be r in
      if size64 < 0L || size64 > Int64.of_int max_int then
        Error (Printf.sprintf "invalid omitted size %Ld" size64)
      else
        let* digest_hex = read_string r in
        let* reason = read_string r in
        Ok (Omitted { size = Int64.to_int size64; digest_hex; reason })
  | _ -> Error (Printf.sprintf "invalid kind tag %d" tag)

(* Public operations *)

let composite_key ~stream ~entity_type ~key : string =
  let sl = Int.to_string (String.length stream) in
  let el = Int.to_string (String.length entity_type) in
  let kl = Int.to_string (String.length key) in
  let sl_n = String.length sl and s_n = String.length stream in
  let el_n = String.length el and e_n = String.length entity_type in
  let kl_n = String.length kl and k_n = String.length key in
  let b = Bytes.create (sl_n + s_n + el_n + e_n + kl_n + k_n + 5) in
  let p = ref 0 in
  Bytes.blit_string sl 0 b !p sl_n; p := !p + sl_n; Bytes.unsafe_set b !p ':'; incr p;
  Bytes.blit_string stream 0 b !p s_n; p := !p + s_n; Bytes.unsafe_set b !p '/'; incr p;
  Bytes.blit_string el 0 b !p el_n; p := !p + el_n; Bytes.unsafe_set b !p ':'; incr p;
  Bytes.blit_string entity_type 0 b !p e_n; p := !p + e_n; Bytes.unsafe_set b !p '/'; incr p;
  Bytes.blit_string kl 0 b !p kl_n; p := !p + kl_n; Bytes.unsafe_set b !p ':'; incr p;
  Bytes.blit_string key 0 b !p k_n;
  Bytes.unsafe_to_string b

let crc_hdr_v1 = Crc.crc32c_update Crc.crc32c_init header_magic_v1 0 5
let crc_hdr_v2 = Crc.crc32c_update Crc.crc32c_init header_magic 0 5

let put_header_fields buf ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
    ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis ~refs =
  put_string buf lineage; put_string buf stream; put_i64_be buf epoch; put_i64_be buf lsn;
  put_string buf request_id; put_opt_i64 buf prev_key_lsn; put_i64_be buf rev;
  put_i64_be buf commit_ts_ms; put_i64_be buf valid_from_ms; put_opt_i64 buf valid_to_ms;
  put_string buf entity_type; put_string buf key; put_kind buf kind;
  put_provenance buf format ~schema ~author ~basis; put_refs buf refs

let payload_digest ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis
    ~refs ~payload : string =
  let buf = Buffer.create (64 + String.length payload) in
  Buffer.add_string buf payload_magic;
  put_i64_be buf valid_from_ms; put_opt_i64 buf valid_to_ms;
  put_string buf entity_type; put_string buf key; put_kind buf kind;
  put_provenance buf Current ~schema ~author ~basis; put_refs buf refs; put_string buf payload;
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string (Buffer.contents buf))

let provenance_error ~schema ~author ~basis =
  let bad_cursor (c : cursor) = c.lineage = "" || c.stream = "" || c.epoch < 0L || c.lsn < 0L in
  if schema = "" then Some "schema identity is required"
  else if author = "" then Some "author is required"
  else if List.exists bad_cursor basis then
    Some "basis cursors need lineage, stream and non-negative epoch and lsn"
  else None

let header_wire ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
    ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis ~refs : string =
  let buf = Buffer.create 128 in
  Buffer.add_string buf (match format with Legacy_v1 -> header_magic_v1 | Current -> header_magic);
  put_header_fields buf ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
    ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis ~refs;
  Buffer.contents buf

let make_and_encode ?(lineage = "default") ?(stream = "default") ~epoch ~lsn ?(request_id = "")
    ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms ?valid_to_ms ~entity_type ~key
    ?(kind = Live) ?(schema = "") ?(author = "") ?(basis = []) ?(refs = []) ~prev_frame_crc
    payload : t * string =
  let format = Current in
  let buf = Buffer.create (160 + String.length payload) in
  Buffer.add_string buf record_magic;
  put_header_fields buf ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
    ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis ~refs;
  let hdr_end = Buffer.length buf in
  put_string buf payload;
  let crc_off = Buffer.length buf in
  Buffer.add_string buf "\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000";
  let b = Buffer.to_bytes buf in
  let header_crc = Crc.crc32c_final (Crc.crc32c_update crc_hdr_v2 (Bytes.unsafe_to_string b) 5 (hdr_end - 5)) in
  let payload_crc = Crc.crc32c payload in
  let chain_crc = Crc.chain ~prev_crc:prev_frame_crc ~header_crc ~payload_crc in
  Bytes.set_int32_be b crc_off header_crc;
  Bytes.set_int32_be b (crc_off + 4) payload_crc;
  Bytes.set_int32_be b (crc_off + 8) prev_frame_crc;
  Bytes.set_int32_be b (crc_off + 12) chain_crc;
  ({ format; lineage; stream; epoch; lsn; request_id; prev_key_lsn; rev; commit_ts_ms;
     valid_from_ms; valid_to_ms; entity_type; key; kind; schema; author; basis; refs; payload;
     header_crc; payload_crc; prev_frame_crc; chain_crc }, Bytes.unsafe_to_string b)

let make ?lineage ?stream ~epoch ~lsn ?request_id ~prev_key_lsn ~rev ~commit_ts_ms
    ~valid_from_ms ?valid_to_ms ~entity_type ~key ?kind ?schema ?author ?basis ?refs
    ~prev_frame_crc payload : t =
  fst (make_and_encode ?lineage ?stream ~epoch ~lsn ?request_id ~prev_key_lsn ~rev ~commit_ts_ms
         ~valid_from_ms ?valid_to_ms ~entity_type ~key ?kind ?schema ?author ?basis ?refs
         ~prev_frame_crc payload)

let verify ~expected_prev_crc (f : t) : bool =
  let hwire =
    header_wire ~format:f.format ~lineage:f.lineage ~stream:f.stream ~epoch:f.epoch
      ~lsn:f.lsn ~request_id:f.request_id ~prev_key_lsn:f.prev_key_lsn ~rev:f.rev
      ~commit_ts_ms:f.commit_ts_ms ~valid_from_ms:f.valid_from_ms
      ~valid_to_ms:f.valid_to_ms ~entity_type:f.entity_type ~key:f.key ~kind:f.kind
      ~schema:f.schema ~author:f.author ~basis:f.basis ~refs:f.refs
  in
  let hcrc = Crc.crc32c hwire and pcrc = Crc.crc32c f.payload in
  let ccrc = Crc.chain ~prev_crc:expected_prev_crc ~header_crc:hcrc ~payload_crc:pcrc in
  f.prev_frame_crc = expected_prev_crc && f.header_crc = hcrc && f.payload_crc = pcrc && f.chain_crc = ccrc

let is_valid_at ~valid_at (f : t) : bool =
  f.valid_from_ms <= valid_at
  && match f.valid_to_ms with None -> true | Some vt -> valid_at < vt

let encode_record (f : t) : string =
  let buf = Buffer.create (160 + String.length f.payload) in
  Buffer.add_string buf (match f.format with Legacy_v1 -> record_magic_v1 | Current -> record_magic);
  put_header_fields buf ~format:f.format ~lineage:f.lineage ~stream:f.stream ~epoch:f.epoch
    ~lsn:f.lsn ~request_id:f.request_id ~prev_key_lsn:f.prev_key_lsn ~rev:f.rev
    ~commit_ts_ms:f.commit_ts_ms ~valid_from_ms:f.valid_from_ms ~valid_to_ms:f.valid_to_ms
    ~entity_type:f.entity_type ~key:f.key ~kind:f.kind ~schema:f.schema ~author:f.author
    ~basis:f.basis ~refs:f.refs;
  put_string buf f.payload;
  put_i32_be buf f.header_crc; put_i32_be buf f.payload_crc;
  put_i32_be buf f.prev_frame_crc; put_i32_be buf f.chain_crc;
  Buffer.contents buf

let decode_inner (data : string) : (t * int * int * int, string) result =
  let r = make_reader data in
  let* magic = read_bytes_exact r (String.length record_magic) in
  let format =
    if magic = record_magic then Some Current
    else if magic = record_magic_v1 then Some Legacy_v1
    else None
  in
  match format with
  | None -> Error "invalid frame magic or unsupported version"
  | Some format ->
    let* lineage = read_string r in
    let* stream = read_string r in
    let* epoch = read_i64_be r in
    let* lsn = read_i64_be r in
    let* request_id = read_string r in
    let* prev_key_lsn = read_opt_i64 r in
    let* rev = read_i64_be r in
    let* commit_ts_ms = read_i64_be r in
    let* valid_from_ms = read_i64_be r in
    let* valid_to_ms = read_opt_i64 r in
    let* entity_type = read_string r in
    let* key = read_string r in
    let* kind = read_kind r in
    let* schema, author, basis = read_provenance r format in
    let* refs = read_refs r in
    let hdr_end = r.pos in
    let* payload_len = read_u32_len r in
    let payload_off = r.pos in
    let* payload = read_bytes_exact r payload_len in
    let* header_crc = read_i32_be r in
    let* payload_crc = read_i32_be r in
    let* prev_frame_crc = read_i32_be r in
    let* chain_crc = read_i32_be r in
    if r.pos <> r.len then
      Error (Printf.sprintf "trailing bytes after frame: %d unread" (r.len - r.pos))
    else
      Ok ({ format; lineage; stream; epoch; lsn; request_id; prev_key_lsn; rev; commit_ts_ms;
            valid_from_ms; valid_to_ms; entity_type; key; kind; schema; author; basis; refs;
            payload; header_crc; payload_crc; prev_frame_crc; chain_crc },
          hdr_end, payload_off, payload_len)

let decode_record (data : string) : (t, string) result =
  match decode_inner data with Ok (f, _, _, _) -> Ok f | Error _ as e -> e

let decode_and_verify ?(any_prev = false) ~expected_prev_crc (data : string) : (t, string) result =
  match decode_inner data with
  | Error _ as e -> e
  | Ok (f, hdr_end, payload_off, payload_len) ->
      let init_crc = match f.format with Legacy_v1 -> crc_hdr_v1 | Current -> crc_hdr_v2 in
      let hcrc = Crc.crc32c_final (Crc.crc32c_update init_crc data 5 (hdr_end - 5)) in
      let pcrc = Crc.crc32c_sub data payload_off payload_len in
      let exp_prev = if any_prev then f.prev_frame_crc else expected_prev_crc in
      let ccrc = Crc.chain ~prev_crc:exp_prev ~header_crc:hcrc ~payload_crc:pcrc in
      if f.prev_frame_crc = exp_prev && f.header_crc = hcrc && f.payload_crc = pcrc && f.chain_crc = ccrc then
        Ok f
      else Error "committed frame identity mismatch"

let digest_material (f : t) : string =
  let canonical = encode_record f in
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string canonical)

let str_eq_slice (data : string) off len (exp : string) =
  len = String.length exp &&
  let rec loop i = i = len || (String.unsafe_get data (off + i) = String.unsafe_get exp i && loop (i + 1)) in
  loop 0

let verify_raw ?(any_prev = false) ~expected_prev_crc ~expected_lineage ~expected_stream
    (data : string) ~off ~len : (int64 * int64 * int32 * int32, string) result =
  let stop = off + len and pos = ref off in
  let need k = if k < 0 || k > stop - !pos then failwith "truncated frame" in
  let skip k = need k; pos := !pos + k in
  let u8 () = need 1; let v = Char.code (String.unsafe_get data !pos) in incr pos; v in
  let i32 () = need 4; let v = String.get_int32_be data !pos in pos := !pos + 4; v in
  let i64 () = need 8; let v = String.get_int64_be data !pos in pos := !pos + 8; v in
  let u32 () = match Int32.unsigned_to_int (i32 ()) with Some n when n >= 0 -> n | _ -> failwith "bad u32" in
  let skip_str () = skip (u32 ()) in
  let skip_opt64 () = match u8 () with 0 -> () | 1 -> skip 8 | _ -> failwith "invalid option tag" in
  try
    need 5;
    let init_crc, is_v2 =
      if str_eq_slice data !pos 5 record_magic then (crc_hdr_v2, true)
      else if str_eq_slice data !pos 5 record_magic_v1 then (crc_hdr_v1, false)
      else failwith "invalid frame magic or unsupported version"
    in
    pos := !pos + 5;
    let ll = u32 () in need ll; if not (str_eq_slice data !pos ll expected_lineage) then failwith "lineage mismatch"; pos := !pos + ll;
    let sl = u32 () in need sl; if not (str_eq_slice data !pos sl expected_stream) then failwith "stream mismatch"; pos := !pos + sl;
    let epoch = i64 () and lsn = i64 () in
    skip_str (); skip_opt64 (); skip 24; skip_opt64 (); skip_str (); skip_str ();
    (match u8 () with
     | 0 | 1 -> () | 2 -> skip 8
     | 3 -> let sz = i64 () in if sz < 0L || sz > Int64.of_int max_int then failwith "invalid omitted size"; skip_str (); skip_str ()
     | _ -> failwith "invalid kind tag");
    if is_v2 then (
      skip_str (); skip_str ();
      let nb = u32 () in if nb > (stop - !pos) / 24 then failwith "invalid basis count";
      for _ = 1 to nb do skip_str (); skip_str (); skip 16 done);
    let nr = u32 () in if nr > (stop - !pos) / 17 then failwith "invalid ref count";
    for _ = 1 to nr do skip_str (); skip_str (); skip_str (); skip_str (); skip_opt64 () done;
    let hdr_end = !pos in
    let plen = u32 () in let poff = !pos in skip plen;
    let header_crc = i32 () and payload_crc = i32 () and prev_frame_crc = i32 () and chain_crc = i32 () in
    if !pos <> stop then failwith "trailing bytes after frame";
    let hcrc = Crc.crc32c_final (Crc.crc32c_update init_crc data (off + 5) (hdr_end - off - 5)) in
    let pcrc = Crc.crc32c_sub data poff plen in
    let exp_prev = if any_prev then prev_frame_crc else expected_prev_crc in
    let ccrc = Crc.chain ~prev_crc:exp_prev ~header_crc:hcrc ~payload_crc:pcrc in
    if prev_frame_crc = exp_prev && header_crc = hcrc && payload_crc = pcrc && chain_crc = ccrc then
      Ok (epoch, lsn, prev_frame_crc, chain_crc)
    else Error "committed frame identity mismatch"
  with Failure e -> Error e
