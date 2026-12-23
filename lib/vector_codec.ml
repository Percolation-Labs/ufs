(* Math, Walsh-Hadamard + 1-bit RaBitQ binary quantization, symmetric int8
   encoding, and CRC32C-checked sidecar line codec for Vector_index. *)

type encoded_vec = { bin : int64 array; int8 : bytes; scale : float }

type decoded_line =
  | Cursor of { model_id : string; dims : int; lsn : int64 }
  | Entry of {
      model_id : string; dims : int; stream : string; entity_type : string;
      key : string; rev : int64; lsn : int64; field : string; enc : encoded_vec;
    }

let next_pow2 n =
  let rec loop p = if p >= n then p else loop (p lsl 1) in
  loop 1

let valid_token s =
  s <> "" && String.for_all (fun c -> c <> '\t' && c <> '\n' && c <> '\r') s

let deterministic_signs ~model_id ~pad_dims =
  let h = Crc.blake2b_256_hex [ Printf.sprintf "rabitq|%s|%d" model_id pad_dims ] in
  let seed = ref 0L in
  for i = 0 to 15 do
    let d =
      match h.[i] with
      | '0' .. '9' as c -> Char.code c - Char.code '0'
      | 'a' .. 'f' as c -> 10 + Char.code c - Char.code 'a'
      | _ -> 0
    in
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
        a.(!i + j) <- u +. v;
        a.(!i + j + !len) <- u -. v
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
    else
      let inv = 1.0 /. sqrt !sum_sq in
      Ok (Array.init n (fun i -> v.(i) *. inv))

let encode_binary ~signs ~pad_dims (unit_v : float array) : int64 array =
  let rot = Array.make pad_dims 0.0 in
  for i = 0 to Array.length unit_v - 1 do rot.(i) <- unit_v.(i) *. signs.(i) done;
  fwht rot;
  let out = Array.make ((pad_dims + 63) / 64) 0L in
  for i = 0 to pad_dims - 1 do
    if rot.(i) >= 0.0 then
      let w = i lsr 6 and b = i land 63 in
      out.(w) <- Int64.(logor out.(w) (shift_left 1L b))
  done;
  out

let encode_int8 (unit_v : float array) : bytes * float =
  let n = Array.length unit_v and max_abs = ref 0.0 in
  for i = 0 to n - 1 do
    let a = Float.abs unit_v.(i) in
    if a > !max_abs then max_abs := a
  done;
  let scale = if !max_abs <= 1e-12 then 1.0 else !max_abs /. 127.0 in
  let inv = 1.0 /. scale and buf = Bytes.create n in
  for i = 0 to n - 1 do
    let q = max (-127) (min 127 (int_of_float (Float.round (unit_v.(i) *. inv)))) in
    Bytes.set buf i (Char.chr (q land 0xFF))
  done;
  (buf, scale)

let popcount64 (x : int64) : int =
  let open Int64 in
  let x = sub x (logand (shift_right_logical x 1) 0x5555555555555555L) in
  let x = add (logand x 0x3333333333333333L) (logand (shift_right_logical x 2) 0x3333333333333333L) in
  let x = logand (add x (shift_right_logical x 4)) 0x0f0f0f0f0f0f0f0fL in
  to_int (shift_right_logical (mul x 0x0101010101010101L) 56)

let hamming (a : int64 array) (b : int64 array) : int =
  let acc = ref 0 in
  for i = 0 to Array.length a - 1 do acc := !acc + popcount64 (Int64.logxor a.(i) b.(i)) done;
  !acc

let dot_int8 (q_unit : float array) (b : bytes) (scale : float) : float =
  let acc = ref 0.0 in
  for i = 0 to Array.length q_unit - 1 do
    let raw = Char.code (Bytes.get b i) in
    let s = if raw >= 128 then raw - 256 else raw in
    acc := !acc +. (q_unit.(i) *. float_of_int s)
  done;
  !acc *. scale

let hex_chars = "0123456789abcdef"
let bytes_to_hex (b : bytes) =
  let n = Bytes.length b in
  let out = Bytes.create (n * 2) in
  for i = 0 to n - 1 do
    let v = Char.code (Bytes.get b i) in
    Bytes.set out (i * 2) hex_chars.[v lsr 4];
    Bytes.set out (i * 2 + 1) hex_chars.[v land 0x0F]
  done;
  Bytes.unsafe_to_string out

let hex_val = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> 10 + Char.code c - Char.code 'a'
  | 'A' .. 'F' as c -> 10 + Char.code c - Char.code 'A'
  | _ -> raise Exit

let hex_to_bytes (s : string) : bytes option =
  let n = String.length s in
  if n mod 2 <> 0 then None
  else
    try
      let out = Bytes.create (n / 2) in
      for i = 0 to (n / 2) - 1 do
        Bytes.set out i (Char.chr ((hex_val s.[i * 2] lsl 4) lor hex_val s.[i * 2 + 1]))
      done;
      Some out
    with Exit -> None

let bin_to_hex (arr : int64 array) =
  let b = Bytes.create (Array.length arr * 8) in
  Array.iteri (fun i w -> Bytes.set_int64_le b (i * 8) w) arr;
  bytes_to_hex b

let hex_to_bin ~words s =
  match hex_to_bytes s with
  | Some b when Bytes.length b = words * 8 ->
      Some (Array.init words (fun i -> Bytes.get_int64_le b (i * 8)))
  | _ -> None

let frame_line body = Printf.sprintf "%08lx\t%s\n" (Crc.crc32c body) body

let encode_cursor_line ~model_id ~dims ~lsn =
  frame_line (Printf.sprintf "C\t%s\t%d\t%Ld" model_id dims lsn)

let encode_entry_line ~model_id ~dims ~stream ~entity_type ~key ~rev ~lsn ~field enc =
  frame_line
    (Printf.sprintf "V\t%s\t%d\t%s\t%s\t%s\t%Ld\t%Ld\t%s\t%Ld\t%s\t%s"
       model_id dims stream entity_type key rev lsn field
       (Int64.bits_of_float enc.scale) (bin_to_hex enc.bin) (bytes_to_hex enc.int8))

let decode_line line : decoded_line option =
  match String.index_opt line '\t' with
  | None -> None
  | Some sep -> (
      let crc_s = String.sub line 0 sep in
      let body = String.sub line (sep + 1) (String.length line - sep - 1) in
      if crc_s <> Printf.sprintf "%08lx" (Crc.crc32c body) then None
      else
        match String.split_on_char '\t' body with
        | [ "C"; model_id; dims_s; lsn_s ] -> (
            match (int_of_string_opt dims_s, Int64.of_string_opt lsn_s) with
            | Some dims, Some lsn -> Some (Cursor { model_id; dims; lsn })
            | _ -> None)
        | [ "V"; model_id; dims_s; stream; entity_type; key; rev_s; lsn_s; field; scale_s; bin_h; i8_h ] -> (
            match (int_of_string_opt dims_s, Int64.of_string_opt rev_s,
                   Int64.of_string_opt lsn_s, Int64.of_string_opt scale_s) with
            | Some dims, Some rev, Some lsn, Some scale_bits when dims > 0 -> (
                let words = (next_pow2 dims + 63) / 64 in
                match (hex_to_bin ~words bin_h, hex_to_bytes i8_h) with
                | Some bin, Some int8 when Bytes.length int8 = dims ->
                    Some
                      (Entry
                         {
                           model_id; dims; stream; entity_type; key; rev; lsn; field;
                           enc = { bin; int8; scale = Int64.float_of_bits scale_bits };
                         })
                | _ -> None)
            | _ -> None)
        | _ -> None)
