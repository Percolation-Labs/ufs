(* Canonical deterministic binary codec for Raft Normal append/batch commands. *)

let magic = "RCLC\000\001"

let put_u8 b v = Buffer.add_uint8 b v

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

let put_opt_u64 b = function
  | None -> put_u8 b 0
  | Some v ->
      put_u8 b 1;
      put_u64 b v

let put_kind b = function
  | Frame.Live -> put_u8 b 0
  | Frame.Tombstone -> put_u8 b 1
  | Frame.Retract lsn ->
      put_u8 b 2;
      put_u64 b lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      put_u8 b 3;
      put_u32 b size;
      put_s b digest_hex;
      put_s b reason

let put_cursor b (c : Frame.cursor) =
  put_s b c.lineage;
  put_s b c.stream;
  put_u64 b c.epoch;
  put_u64 b c.lsn

let put_ref b (r : Frame.ref_edge) =
  put_s b r.edge_kind;
  put_s b r.target_stream;
  put_s b r.target_type;
  put_s b r.target_key;
  put_opt_u64 b r.target_rev

let put_input b (i : Disk_store.append_input) =
  put_s b i.request_id;
  put_u64 b i.commit_ts_ms;
  put_u64 b i.valid_from_ms;
  put_opt_u64 b i.valid_to_ms;
  put_s b i.entity_type;
  put_s b i.key;
  put_kind b i.kind;
  put_s b i.schema;
  put_s b i.author;
  put_u32 b (List.length i.basis);
  List.iter (put_cursor b) i.basis;
  put_u32 b (List.length i.refs);
  List.iter (put_ref b) i.refs;
  put_s b i.payload

let validate_input (i : Disk_store.append_input) =
  if String.trim i.request_id = "" then
    Error "request_id is required in replicated mode"
  else
    match Frame.provenance_error ~schema:i.schema ~author:i.author ~basis:i.basis with
    | Some reason -> Error reason
    | None -> Ok ()

let encode_batch (inputs : Disk_store.append_input list) =
  let rec check = function
    | [] -> Ok ()
    | x :: xs -> ( match validate_input x with Ok () -> check xs | Error e -> Error e )
  in
  match check inputs with
  | Error e -> Error e
  | Ok () ->
      let b = Buffer.create 128 in
      Buffer.add_string b magic;
      put_u32 b (List.length inputs);
      List.iter (put_input b) inputs;
      Ok (Buffer.contents b)

type cur = { s : string; mutable pos : int }

let get_u8 c =
  if c.pos >= String.length c.s then failwith "truncated u8";
  let v = Char.code c.s.[c.pos] in
  c.pos <- c.pos + 1;
  v

let get_u32 c =
  if c.pos + 4 > String.length c.s then failwith "truncated u32";
  let v = Int32.to_int (String.get_int32_be c.s c.pos) in
  c.pos <- c.pos + 4;
  if v < 0 then failwith "negative u32";
  v

let get_u64 c =
  if c.pos + 8 > String.length c.s then failwith "truncated u64";
  let v = String.get_int64_be c.s c.pos in
  c.pos <- c.pos + 8;
  v

let get_s c =
  let n = get_u32 c in
  if c.pos + n > String.length c.s then failwith "truncated string";
  let out = String.sub c.s c.pos n in
  c.pos <- c.pos + n;
  out

let get_opt_u64 c =
  match get_u8 c with
  | 0 -> None
  | 1 -> Some (get_u64 c)
  | _ -> failwith "invalid option tag"

let get_list c f =
  let n = get_u32 c in
  let rec loop acc = function 0 -> List.rev acc | k -> loop (f c :: acc) (k - 1) in
  loop [] n

let get_kind c =
  match get_u8 c with
  | 0 -> Frame.Live
  | 1 -> Frame.Tombstone
  | 2 -> Frame.Retract (get_u64 c)
  | 3 ->
      let size = get_u32 c in
      let digest_hex = get_s c in
      Frame.Omitted { size; digest_hex; reason = get_s c }
  | _ -> failwith "invalid frame kind"

let get_cursor c : Frame.cursor =
  let lineage = get_s c in
  let stream = get_s c in
  let epoch = get_u64 c in
  { lineage; stream; epoch; lsn = get_u64 c }

let get_ref c : Frame.ref_edge =
  let edge_kind = get_s c in
  let target_stream = get_s c in
  let target_type = get_s c in
  let target_key = get_s c in
  { edge_kind; target_stream; target_type; target_key; target_rev = get_opt_u64 c }

let get_input c : Disk_store.append_input =
  let request_id = get_s c in
  let commit_ts_ms = get_u64 c in
  let valid_from_ms = get_u64 c in
  let valid_to_ms = get_opt_u64 c in
  let entity_type = get_s c in
  let key = get_s c in
  let kind = get_kind c in
  let schema = get_s c in
  let author = get_s c in
  let basis = get_list c get_cursor in
  let refs = get_list c get_ref in
  let payload = get_s c in
  {
    request_id;
    commit_ts_ms;
    valid_from_ms;
    valid_to_ms;
    entity_type;
    key;
    kind;
    schema;
    author;
    basis;
    refs;
    payload;
  }

let decode_batch s =
  if s = "" then Ok []
  else if String.length s < String.length magic + 4 || String.sub s 0 (String.length magic) <> magic then
    Error "invalid raft command magic"
  else
    try
      let c = { s; pos = String.length magic } in
      let items = get_list c get_input in
      if c.pos <> String.length s then Error "trailing bytes in raft command" else Ok items
    with Failure msg -> Error msg
