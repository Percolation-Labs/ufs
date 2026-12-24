(* Castagnoli CRC32C (unboxed 63-bit slicing-by-4) and cryptographic
   BLAKE2B-256 digests using pure OCaml 5 stdlib. *)

let poly = 0x82F63B78

let t0 =
  Array.init 256 (fun i ->
      let c = ref i in
      for _ = 0 to 7 do
        if !c land 1 <> 0 then c := (!c lsr 1) lxor poly else c := !c lsr 1
      done;
      !c land 0xFFFFFFFF)

let make_next prev =
  Array.init 256 (fun i ->
      let v = Array.unsafe_get prev i in
      ((v lsr 8) lxor Array.unsafe_get t0 (v land 0xFF)) land 0xFFFFFFFF)

let t1 = make_next t0
let t2 = make_next t1
let t3 = make_next t2

let crc32c_sub (s : string) (off : int) (len : int) : int32 =
  let c = ref 0xFFFFFFFF in
  let i = ref off and stop4 = off + len - 4 in
  while !i <= stop4 do
    let v = !c in
    let b0 = Char.code (String.unsafe_get s !i) in
    let b1 = Char.code (String.unsafe_get s (!i + 1)) in
    let b2 = Char.code (String.unsafe_get s (!i + 2)) in
    let b3 = Char.code (String.unsafe_get s (!i + 3)) in
    c :=
      Array.unsafe_get t3 ((v lxor b0) land 0xFF)
      lxor Array.unsafe_get t2 (((v lsr 8) lxor b1) land 0xFF)
      lxor Array.unsafe_get t1 (((v lsr 16) lxor b2) land 0xFF)
      lxor Array.unsafe_get t0 (((v lsr 24) lxor b3) land 0xFF);
    i := !i + 4
  done;
  let stop = off + len in
  while !i < stop do
    let v = !c in
    let byte = Char.code (String.unsafe_get s !i) in
    c := (v lsr 8) lxor Array.unsafe_get t0 ((v lxor byte) land 0xFF);
    incr i
  done;
  Int32.of_int (!c lxor 0xFFFFFFFF)

let crc32c (s : string) : int32 = crc32c_sub s 0 (String.length s)

let hex_digits = "0123456789abcdef"

let put_hex8 (b : bytes) off (v : int32) =
  let x = Int32.to_int v in
  Bytes.unsafe_set b off (String.unsafe_get hex_digits ((x lsr 28) land 0xF));
  Bytes.unsafe_set b (off + 1) (String.unsafe_get hex_digits ((x lsr 24) land 0xF));
  Bytes.unsafe_set b (off + 2) (String.unsafe_get hex_digits ((x lsr 20) land 0xF));
  Bytes.unsafe_set b (off + 3) (String.unsafe_get hex_digits ((x lsr 16) land 0xF));
  Bytes.unsafe_set b (off + 4) (String.unsafe_get hex_digits ((x lsr 12) land 0xF));
  Bytes.unsafe_set b (off + 5) (String.unsafe_get hex_digits ((x lsr 8) land 0xF));
  Bytes.unsafe_set b (off + 6) (String.unsafe_get hex_digits ((x lsr 4) land 0xF));
  Bytes.unsafe_set b (off + 7) (String.unsafe_get hex_digits (x land 0xF))

let chain ~prev_crc ~header_crc ~payload_crc : int32 =
  let b = Bytes.create 26 in
  put_hex8 b 0 prev_crc;
  Bytes.unsafe_set b 8 ':';
  put_hex8 b 9 header_crc;
  Bytes.unsafe_set b 17 ':';
  put_hex8 b 18 payload_crc;
  crc32c_sub (Bytes.unsafe_to_string b) 0 26

let blake2b_256_hex (parts : string list) : string =
  let combined = String.concat "\x1f" parts in
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string combined)
