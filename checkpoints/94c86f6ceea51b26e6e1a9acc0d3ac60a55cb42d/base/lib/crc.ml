(* Castagnoli CRC32C and cryptographic BLAKE2B-256 digests using OCaml 5 stdlib. *)

let poly = 0x82F63B78l

let table =
  Array.init 256 (fun i ->
      let c = ref (Int32.of_int i) in
      for _ = 0 to 7 do
        if Int32.logand !c 1l <> 0l then
          c := Int32.logxor (Int32.shift_right_logical !c 1) poly
        else
          c := Int32.shift_right_logical !c 1
      done;
      !c)

let crc32c (s : string) : int32 =
  let c = ref 0xFFFFFFFFl in
  for i = 0 to String.length s - 1 do
    let byte = Char.code s.[i] in
    let idx = Int32.to_int (Int32.logand (Int32.logxor !c (Int32.of_int byte)) 0xFFl) in
    c := Int32.logxor (Int32.shift_right_logical !c 8) table.(idx)
  done;
  Int32.logxor !c 0xFFFFFFFFl

let chain ~prev_crc ~header_crc ~payload_crc : int32 =
  crc32c (Printf.sprintf "%08lx:%08lx:%08lx" prev_crc header_crc payload_crc)

let blake2b_256_hex (parts : string list) : string =
  let combined = String.concat "\x1f" parts in
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string combined)
