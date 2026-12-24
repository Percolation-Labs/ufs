(* Math, Walsh-Hadamard + 1-bit RaBitQ binary quantization, symmetric int8
   encoding, and CRC32C-checked binary/legacy sidecar codec for Vector_index. *)

type encoded_vec = { bin : int64 array; bin32 : int array; int8 : bytes; scale : float }

type decoded_line =
  | Cursor of { model_id : string; dims : int; lsn : int64 }
  | Entry of {
      model_id : string; dims : int; stream : string; entity_type : string;
      key : string; rev : int64; lsn : int64; field : string; enc : encoded_vec;
    }

let next_pow2 n = let rec loop p = if p >= n then p else loop (p lsl 1) in loop 1
let valid_token s = s <> "" && String.for_all (fun c -> c <> '\t' && c <> '\n' && c <> '\r') s

let hex_val = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> 10 + Char.code c - Char.code 'a'
  | 'A' .. 'F' as c -> 10 + Char.code c - Char.code 'A'
  | _ -> raise Exit

let deterministic_signs ~model_id ~pad_dims =
  let h = Crc.blake2b_256_hex [ Printf.sprintf "rabitq|%s|%d" model_id pad_dims ] in
  let seed = ref 0L in
  for i = 0 to 15 do
    let d = try hex_val h.[i] with Exit -> 0 in
    seed := Int64.(logor (shift_left !seed 4) (of_int d))
  done;
  if !seed = 0L then seed := 0x9e3779b97f4a7c15L;
  Array.init pad_dims (fun _ ->
      let x = !seed in
      let x = Int64.(logxor x (shift_left x 13)) in
      let x = Int64.(logxor x (shift_right_logical x 7)) in
      let x = Int64.(logxor x (shift_left x 17)) in
      seed := x;
      if Int64.(logand x 1L) = 0L then 1.0 else -1.0)

(* In-place Fast Walsh-Hadamard Transform (orthogonal up to 1/sqrt(n)). *)
let fwht (a : float array) =
  let n = Array.length a and len = ref 1 in
  while !len < n do
    let step = !len lsl 1 and i = ref 0 in
    while !i < n do
      for j = 0 to !len - 1 do
        let u = a.(!i + j) and v = a.(!i + j + !len) in
        a.(!i + j) <- u +. v; a.(!i + j + !len) <- u -. v
      done;
      i := !i + step
    done;
    len := step
  done

let normalize (v : float array) : (float array, string) result =
  let n = Array.length v in
  if n = 0 then Error "vector must be non-empty"
  else
    let sum_sq = ref 0.0 and ok = ref true in
    for i = 0 to n - 1 do
      let x = v.(i) in
      if not (Float.is_finite x) then ok := false else sum_sq := !sum_sq +. (x *. x)
    done;
    if not !ok then Error "vector contains NaN or infinite component"
    else if !sum_sq <= 1e-24 then Error "vector must have non-zero L2 norm"
    else let inv = 1.0 /. sqrt !sum_sq in Ok (Array.init n (fun i -> v.(i) *. inv))

let encode_binary ~signs ~pad_dims (unit_v : float array) : int64 array =
  let rot = Array.make pad_dims 0.0 in
  for i = 0 to Array.length unit_v - 1 do rot.(i) <- unit_v.(i) *. signs.(i) done;
  fwht rot;
  let out = Array.make ((pad_dims + 63) / 64) 0L in
  for i = 0 to pad_dims - 1 do
    if rot.(i) >= 0.0 then
      let w = i lsr 6 in out.(w) <- Int64.(logor out.(w) (shift_left 1L (i land 63)))
  done;
  out

let encode_int8 (unit_v : float array) : bytes * float =
  let n = Array.length unit_v and max_abs = ref 0.0 in
  for i = 0 to n - 1 do let a = Float.abs unit_v.(i) in if a > !max_abs then max_abs := a done;
  let scale = if !max_abs <= 1e-12 then 1.0 else !max_abs /. 127.0 in
  let inv = 1.0 /. scale and buf = Bytes.create n in
  for i = 0 to n - 1 do
    let q = max (-127) (min 127 (int_of_float (Float.round (unit_v.(i) *. inv)))) in
    Bytes.set buf i (Char.chr (q land 0xFF))
  done;
  (buf, scale)

let pc16 =
  let b = Bytes.create 65536 in
  Bytes.unsafe_set b 0 '\000';
  for i = 1 to 65535 do Bytes.unsafe_set b i (Char.chr (Char.code (Bytes.unsafe_get b (i lsr 1)) + (i land 1))) done;
  Bytes.unsafe_to_string b

let i8_float = Array.init 256 (fun r -> float_of_int (if r >= 128 then r - 256 else r))

let bin_to_u32 (arr : int64 array) : int array =
  let n = Array.length arr in
  if Sys.int_size >= 33 then
    Array.init (n * 2) (fun idx ->
        let w = Array.unsafe_get arr (idx lsr 1) in
        if idx land 1 = 0 then Int64.to_int (Int64.logand w 0xFFFFFFFFL) else Int64.to_int (Int64.shift_right_logical w 32))
  else
    Array.init (n * 4) (fun idx ->
        let w = Array.unsafe_get arr (idx lsr 2) in
        Int64.to_int (Int64.logand (Int64.shift_right_logical w ((idx land 3) * 16)) 0xFFFFL))

let make_encoded ~bin ~int8 ~scale = { bin; bin32 = bin_to_u32 bin; int8; scale }

let popcount64 (w : int64) : int =
  let p s = Char.code (String.unsafe_get pc16 (Int64.to_int (Int64.logand (Int64.shift_right_logical w s) 0xFFFFL))) in
  p 0 + p 16 + p 32 + p 48

let hamming (a : int64 array) (b : int64 array) : int =
  let n = Array.length a in
  if n <> Array.length b then invalid_arg "Vector_codec.hamming: length mismatch";
  let acc = ref 0 in
  for i = 0 to n - 1 do acc := !acc + popcount64 (Int64.logxor (Array.unsafe_get a i) (Array.unsafe_get b i)) done;
  !acc

let pop32 x = Char.code (String.unsafe_get pc16 (x land 0xFFFF)) + Char.code (String.unsafe_get pc16 ((x lsr 16) land 0xFFFF))

let hamming32 (a : int array) (b : int array) : int =
  let n = Array.length a in
  if n <> Array.length b then invalid_arg "Vector_codec.hamming32: length mismatch";
  let acc = ref 0 in
  for i = 0 to n - 1 do acc := !acc + pop32 (Array.unsafe_get a i lxor Array.unsafe_get b i) done;
  !acc

let hamming32_at (q : int array) (packed : int array) (off : int) (words : int) : int =
  if words = 8 then
    pop32 (Array.unsafe_get q 0 lxor Array.unsafe_get packed off) + pop32 (Array.unsafe_get q 1 lxor Array.unsafe_get packed (off + 1))
    + pop32 (Array.unsafe_get q 2 lxor Array.unsafe_get packed (off + 2)) + pop32 (Array.unsafe_get q 3 lxor Array.unsafe_get packed (off + 3))
    + pop32 (Array.unsafe_get q 4 lxor Array.unsafe_get packed (off + 4)) + pop32 (Array.unsafe_get q 5 lxor Array.unsafe_get packed (off + 5))
    + pop32 (Array.unsafe_get q 6 lxor Array.unsafe_get packed (off + 6)) + pop32 (Array.unsafe_get q 7 lxor Array.unsafe_get packed (off + 7))
  else
    let acc = ref 0 in
    for i = 0 to words - 1 do acc := !acc + pop32 (Array.unsafe_get q i lxor Array.unsafe_get packed (off + i)) done;
    !acc

let dot_int8 (q_unit : float array) (b : bytes) (scale : float) : float =
  let n = Array.length q_unit in
  if n <> Bytes.length b then invalid_arg "Vector_codec.dot_int8: length mismatch";
  let acc = ref 0.0 in
  for i = 0 to n - 1 do
    acc := !acc +. (Array.unsafe_get q_unit i *. Array.unsafe_get i8_float (Char.code (Bytes.unsafe_get b i)))
  done;
  !acc *. scale

let hex_chars = "0123456789abcdef"
let bytes_to_hex (b : bytes) =
  let n = Bytes.length b in let out = Bytes.create (n * 2) in
  for i = 0 to n - 1 do
    let v = Char.code (Bytes.get b i) in
    Bytes.set out (i * 2) hex_chars.[v lsr 4]; Bytes.set out (i * 2 + 1) hex_chars.[v land 0x0F]
  done;
  Bytes.unsafe_to_string out

let hex_to_bytes (s : string) : bytes option =
  let n = String.length s in
  if n mod 2 <> 0 then None
  else try
    let out = Bytes.create (n / 2) in
    for i = 0 to (n / 2) - 1 do Bytes.set out i (Char.chr ((hex_val s.[i * 2] lsl 4) lor hex_val s.[i * 2 + 1])) done;
    Some out
  with Exit -> None

let bin_to_hex (arr : int64 array) =
  let b = Bytes.create (Array.length arr * 8) in
  Array.iteri (fun i w -> Bytes.set_int64_le b (i * 8) w) arr; bytes_to_hex b

let hex_to_bin ~words s =
  match hex_to_bytes s with
  | Some b when Bytes.length b = words * 8 -> Some (Array.init words (fun i -> Bytes.get_int64_le b (i * 8)))
  | _ -> None

let frame_line body = Printf.sprintf "%08lx\t%s\n" (Crc.crc32c body) body
let encode_cursor_line ~model_id ~dims ~lsn = frame_line (Printf.sprintf "C\t%s\t%d\t%Ld" model_id dims lsn)

let encode_entry_line ~model_id ~dims ~stream ~entity_type ~key ~rev ~lsn ~field enc =
  frame_line (Printf.sprintf "V\t%s\t%d\t%s\t%s\t%s\t%Ld\t%Ld\t%s\t%Ld\t%s\t%s"
    model_id dims stream entity_type key rev lsn field (Int64.bits_of_float enc.scale) (bin_to_hex enc.bin) (bytes_to_hex enc.int8))

let decode_line line : decoded_line option =
  match String.index_opt line '\t' with
  | None -> None
  | Some sep ->
      let crc_s = String.sub line 0 sep and body = String.sub line (sep + 1) (String.length line - sep - 1) in
      if crc_s <> Printf.sprintf "%08lx" (Crc.crc32c body) then None
      else
        match String.split_on_char '\t' body with
        | [ "C"; model_id; dims_s; lsn_s ] -> (
            match (int_of_string_opt dims_s, Int64.of_string_opt lsn_s) with
            | Some dims, Some lsn -> Some (Cursor { model_id; dims; lsn })
            | _ -> None)
        | [ "V"; model_id; dims_s; stream; entity_type; key; rev_s; lsn_s; field; scale_s; bin_h; i8_h ] -> (
            match (int_of_string_opt dims_s, Int64.of_string_opt rev_s, Int64.of_string_opt lsn_s, Int64.of_string_opt scale_s) with
            | Some dims, Some rev, Some lsn, Some scale_bits when dims > 0 -> (
                let words = (next_pow2 dims + 63) / 64 in
                match (hex_to_bin ~words bin_h, hex_to_bytes i8_h) with
                | Some bin, Some int8 when Bytes.length int8 = dims ->
                    let enc = make_encoded ~bin ~int8 ~scale:(Int64.float_of_bits scale_bits) in
                    Some (Entry { model_id; dims; stream; entity_type; key; rev; lsn; field; enc })
                | _ -> None)
            | _ -> None)
        | _ -> None

(* Compact binary framing: "VBIN" + u32_be payload_len + payload + u32_be crc32c(payload). *)
let bin_magic = "VBIN"
let tag_cursor = 0x02 and tag_entry = 0x03 and max_frame_payload = 16 * 1024 * 1024

let put_uvarint buf v =
  let rec loop x =
    let b = Int64.to_int (Int64.logand x 0x7FL) and rest = Int64.shift_right_logical x 7 in
    if rest = 0L then Buffer.add_char buf (Char.chr b)
    else (Buffer.add_char buf (Char.chr (b lor 0x80)); loop rest)
  in loop v

let put_str buf s = put_uvarint buf (Int64.of_int (String.length s)); Buffer.add_string buf s

let read_uvarint s len pos =
  let rec loop acc shift p =
    if p >= len || shift > 63 then None
    else let b = Char.code s.[p] in
      if shift = 63 && b > 1 then None
      else
        let v = Int64.logor acc (Int64.shift_left (Int64.of_int (b land 0x7F)) shift) in
        if b land 0x80 = 0 then Some (v, p + 1) else loop v (shift + 7) (p + 1)
  in loop 0L 0 pos

let read_uvarint_int s len pos =
  match read_uvarint s len pos with
  | Some (v, p) when v >= 0L && v <= Int64.of_int max_int -> Some (Int64.to_int v, p) | _ -> None

let read_str s len pos =
  match read_uvarint_int s len pos with
  | Some (n, p) when n >= 0 && n <= len - p -> Some (String.sub s p n, p + n) | _ -> None

let frame_binary payload =
  let plen = String.length payload in let out = Bytes.create (12 + plen) in
  Bytes.blit_string bin_magic 0 out 0 4; Bytes.set_int32_be out 4 (Int32.of_int plen);
  Bytes.blit_string payload 0 out 8 plen; Bytes.set_int32_be out (8 + plen) (Crc.crc32c payload);
  Bytes.unsafe_to_string out

let encode_cursor_frame ~model_id ~dims ~lsn =
  let buf = Buffer.create (16 + String.length model_id) in
  Buffer.add_char buf (Char.chr tag_cursor);
  put_str buf model_id; put_uvarint buf (Int64.of_int dims); put_uvarint buf lsn;
  frame_binary (Buffer.contents buf)

let encode_entry_frame ~model_id ~dims ~stream ~entity_type ~key ~rev ~lsn ~field enc =
  let buf = Buffer.create (64 + (Array.length enc.bin * 8) + dims) in
  Buffer.add_char buf (Char.chr tag_entry);
  put_str buf model_id; put_uvarint buf (Int64.of_int dims);
  put_str buf stream; put_str buf entity_type; put_str buf key;
  put_uvarint buf rev; put_uvarint buf lsn; put_str buf field;
  Buffer.add_int64_be buf (Int64.bits_of_float enc.scale);
  Array.iter (Buffer.add_int64_le buf) enc.bin;
  Buffer.add_bytes buf enc.int8;
  frame_binary (Buffer.contents buf)

let decode_binary_payload s : decoded_line option =
  let ( let* ) = Option.bind in
  let len = String.length s in
  if len < 1 then None
  else match Char.code s.[0] with
  | t when t = tag_cursor ->
      let* model_id, p = read_str s len 1 in
      let* dims, p = read_uvarint_int s len p in
      let* lsn, p = read_uvarint s len p in
      if p = len && valid_token model_id && dims > 0 && dims <= 16384 && lsn >= 0L
      then Some (Cursor { model_id; dims; lsn }) else None
  | t when t = tag_entry ->
      let* model_id, p = read_str s len 1 in
      let* dims, p = read_uvarint_int s len p in
      if dims <= 0 || dims > 16384 || not (valid_token model_id) then None
      else
        let* stream, p = read_str s len p in
        let* entity_type, p = read_str s len p in
        let* key, p = read_str s len p in
        let* rev, p = read_uvarint s len p in
        let* lsn, p = read_uvarint s len p in
        let* field, p = read_str s len p in
        let words = (next_pow2 dims + 63) / 64 in
        let bin_bytes = words * 8 in
        if rev <= 0L || lsn <= 0L || 8 + bin_bytes + dims <> len - p
           || not (valid_token stream && valid_token entity_type && valid_token key && valid_token field)
        then None
        else
          let scale = Int64.float_of_bits (String.get_int64_be s p) in
          if not (Float.is_finite scale) then None
          else
            let bp = p + 8 in
            let bin = Array.init words (fun i -> String.get_int64_le s (bp + (i * 8))) in
            let int8 = Bytes.create dims in
            Bytes.blit_string s (bp + bin_bytes) int8 0 dims;
            Some (Entry { model_id; dims; stream; entity_type; key; rev; lsn; field; enc = make_encoded ~bin ~int8 ~scale })
  | _ -> None
