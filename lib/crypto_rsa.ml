(* Pure-OCaml Montgomery RSA-SHA256 (RFC 8017), PEM decoder, and ASN.1 DER
   parser shared by Grant_jwks and Raft_x509 with zero external deps. *)

type der_node = { tag : int; raw_start : int; raw_len : int; value : string }

let limb_bits = 28
let limb_mask = (1 lsl limb_bits) - 1

let strip_leading_zeros s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && Char.code s.[!i] = 0 do incr i done;
  if !i = n then "" else String.sub s !i (n - !i)

let bytes_to_limbs k s =
  let limbs = Array.make k 0 in
  let n = String.length s in
  let bit_pos = ref 0 in
  for idx = n - 1 downto 0 do
    let byte = Char.code s.[idx] in
    let li = !bit_pos / limb_bits and sh = !bit_pos mod limb_bits in
    if li < k then limbs.(li) <- limbs.(li) lor ((byte lsl sh) land limb_mask);
    if sh > limb_bits - 8 && li + 1 < k then
      limbs.(li + 1) <- limbs.(li + 1) lor (byte lsr (limb_bits - sh));
    bit_pos := !bit_pos + 8
  done;
  limbs

let limbs_to_bytes len limbs =
  let out = Bytes.make len '\x00' and k = Array.length limbs in
  for bi = 0 to len - 1 do
    let bp = bi * 8 in
    let li = bp / limb_bits and sh = bp mod limb_bits in
    let lo = if li < k then (limbs.(li) lsr sh) land 0xFF else 0 in
    let hi =
      if sh > limb_bits - 8 && li + 1 < k then
        (limbs.(li + 1) lsl (limb_bits - sh)) land 0xFF
      else 0
    in
    Bytes.set out (len - 1 - bi) (Char.chr (lo lor hi))
  done;
  Bytes.unsafe_to_string out

let cmp_limbs a b k =
  let rec loop i =
    if i < 0 then 0
    else if a.(i) <> b.(i) then Int.compare a.(i) b.(i)
    else loop (i - 1)
  in
  loop (k - 1)

let sub_limbs_inplace a b k =
  let borrow = ref 0 in
  for i = 0 to k - 1 do
    let v = a.(i) - b.(i) - !borrow in
    if v < 0 then (a.(i) <- v + (1 lsl limb_bits); borrow := 1)
    else (a.(i) <- v; borrow := 0)
  done

let compute_m0_neg_inv m0 =
  let inv = ref 1 in
  for _ = 1 to 5 do inv := (!inv * (2 - (m0 * !inv))) land limb_mask done;
  (- !inv) land limb_mask

let mont_mul a b m m0_ni k =
  let t = Array.make (k + 2) 0 in
  for i = 0 to k - 1 do
    let ai = Array.unsafe_get a i and carry = ref 0 in
    for j = 0 to k - 1 do
      let v = Array.unsafe_get t j + (ai * Array.unsafe_get b j) + !carry in
      Array.unsafe_set t j (v land limb_mask);
      carry := v lsr limb_bits
    done;
    let vk = Array.unsafe_get t k + !carry in
    Array.unsafe_set t k (vk land limb_mask);
    Array.unsafe_set t (k + 1) (Array.unsafe_get t (k + 1) + (vk lsr limb_bits));
    let q = (Array.unsafe_get t 0 * m0_ni) land limb_mask in
    let c2 = ref ((Array.unsafe_get t 0 + (q * Array.unsafe_get m 0)) lsr limb_bits) in
    for j = 1 to k - 1 do
      let v = Array.unsafe_get t j + (q * Array.unsafe_get m j) + !c2 in
      Array.unsafe_set t (j - 1) (v land limb_mask);
      c2 := v lsr limb_bits
    done;
    let v2 = Array.unsafe_get t k + !c2 in
    Array.unsafe_set t (k - 1) (v2 land limb_mask);
    Array.unsafe_set t k (Array.unsafe_get t (k + 1) + (v2 lsr limb_bits));
    Array.unsafe_set t (k + 1) 0
  done;
  let out = Array.sub t 0 k in
  if t.(k) > 0 || cmp_limbs out m k >= 0 then sub_limbs_inplace out m k;
  out

let compute_r2_mod_m m k =
  let r = Array.make k 0 in
  r.(0) <- 1;
  let total_bits = 2 * k * limb_bits in
  for _ = 1 to total_bits do
    let carry = ref 0 in
    for i = 0 to k - 1 do
      let v = (r.(i) lsl 1) lor !carry in
      r.(i) <- v land limb_mask;
      carry := v lsr limb_bits
    done;
    if !carry > 0 || cmp_limbs r m k >= 0 then sub_limbs_inplace r m k
  done;
  r

let mod_pow ~base ~exp ~modulus =
  let m_clean = strip_leading_zeros modulus and b_clean = strip_leading_zeros base in
  let e_clean = strip_leading_zeros exp in
  let m_len = String.length m_clean in
  if m_len = 0 || (Char.code m_clean.[m_len - 1] land 1) = 0 then
    Error "RSA modulus must be positive and odd"
  else if m_len > 1024 then Error "RSA modulus exceeds 8192-bit limit"
  else
    let k = ((m_len * 8) + limb_bits - 1) / limb_bits in
    let m = bytes_to_limbs k m_clean in
    let b_limbs =
      if String.length b_clean > m_len then None
      else
        let bl = bytes_to_limbs k b_clean in
        if cmp_limbs bl m k >= 0 then None else Some bl
    in
    match b_limbs with
    | None -> Error "base >= modulus"
    | Some bl ->
        let m0_ni = compute_m0_neg_inv m.(0) in
        let r2 = compute_r2_mod_m m k in
        let one = Array.make k 0 in
        one.(0) <- 1;
        let acc = ref (mont_mul one r2 m m0_ni k) in
        let base_m = ref (mont_mul bl r2 m m0_ni k) in
        for bi = String.length e_clean - 1 downto 0 do
          let byte = Char.code e_clean.[bi] in
          for bit = 0 to 7 do
            if (byte lsr bit) land 1 <> 0 then acc := mont_mul !acc !base_m m m0_ni k;
            base_m := mont_mul !base_m !base_m m m0_ni k
          done
        done;
        let res = mont_mul !acc one m m0_ni k in
        Ok (limbs_to_bytes (String.length modulus) res)

let sha256_digest_info_prefix =
  "\x30\x31\x30\x0d\x06\x09\x60\x86\x48\x01\x65\x03\x04\x02\x01\x05\x00\x04\x20"

let pkcs1_v15_sha256_em ~k_bytes msg =
  let t = sha256_digest_info_prefix ^ Grant_jwt.sha256_bytes msg in
  let ps_len = k_bytes - String.length t - 3 in
  if ps_len < 8 then Error "RSA key too small for SHA-256 PKCS#1 v1.5"
  else Ok ("\x00\x01" ^ String.make ps_len '\xff' ^ "\x00" ^ t)

let verify_rs256 ~n ~e ~msg ~signature =
  let n_clean = strip_leading_zeros n in
  let k = String.length n_clean in
  if k < 128 || String.length signature <> k then false
  else
    match (pkcs1_v15_sha256_em ~k_bytes:k msg, mod_pow ~base:signature ~exp:e ~modulus:n_clean) with
    | Ok expected, Ok actual -> Grant_jwt.const_time_eq expected actual
    | _ -> false

let sign_rs256 ~n ~d ~msg =
  let n_clean = strip_leading_zeros n in
  let k = String.length n_clean in
  if k < 128 then Error "RSA key too small (< 1024 bits)"
  else
    match pkcs1_v15_sha256_em ~k_bytes:k msg with
    | Error _ as e -> e
    | Ok em -> mod_pow ~base:em ~exp:d ~modulus:n_clean

let b64_std_val = function
  | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
  | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
  | '+' -> 62 | '/' -> 63 | _ -> -1

let base64_decode_std raw =
  let buf = Buffer.create (String.length raw) in
  String.iter (fun c -> match c with ' ' | '\t' | '\r' | '\n' -> () | _ -> Buffer.add_char buf c) raw;
  let s = Buffer.contents buf in
  let n = String.length s in
  if n = 0 || n mod 4 <> 0 then Error "invalid base64 length"
  else
    let out = Buffer.create ((n * 3) / 4) in
    let rec loop i =
      if i >= n then Ok (Buffer.contents out)
      else
        let v0 = b64_std_val s.[i] and v1 = b64_std_val s.[i + 1] in
        if v0 < 0 || v1 < 0 then Error "invalid base64 character"
        else (
          Buffer.add_char out (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
          let c2 = s.[i + 2] and c3 = s.[i + 3] in
          if c2 = '=' then (
            if c3 = '=' && i + 4 = n then Ok (Buffer.contents out) else Error "invalid base64 padding")
          else
            let v2 = b64_std_val c2 in
            if v2 < 0 then Error "invalid base64 character"
            else (
              Buffer.add_char out (Char.chr (((v1 land 15) lsl 4) lor (v2 lsr 2)));
              if c3 = '=' then (
                if i + 4 = n then Ok (Buffer.contents out) else Error "invalid base64 padding")
              else
                let v3 = b64_std_val c3 in
                if v3 < 0 then Error "invalid base64 character"
                else (Buffer.add_char out (Char.chr (((v2 land 3) lsl 6) lor v3)); loop (i + 4))))
    in
    loop 0

let decode_pem ~label pem =
  let begin_m = "-----BEGIN " ^ label ^ "-----" in
  let end_m = "-----END " ^ label ^ "-----" in
  let lines = String.split_on_char '\n' pem |> List.map String.trim in
  let rec find_begin = function
    | [] -> Error ("missing PEM header: " ^ begin_m)
    | l :: rest when l = begin_m -> collect [] rest
    | _ :: rest -> find_begin rest
  and collect acc = function
    | [] -> Error ("missing PEM footer: " ^ end_m)
    | l :: _ when l = end_m -> base64_decode_std (String.concat "" (List.rev acc))
    | l :: rest -> collect (l :: acc) rest
  in
  find_begin lines

let parse_der_at s pos =
  let n = String.length s in
  if pos + 2 > n then Error "truncated DER header"
  else
    let tag = Char.code s.[pos] and l0 = Char.code s.[pos + 1] in
    let hdr_res =
      if l0 < 0x80 then Ok (l0, pos + 2)
      else if l0 = 0x80 then Error "DER indefinite length not allowed"
      else
        let nb = l0 land 0x7F in
        if nb > 4 || pos + 2 + nb > n then Error "invalid DER length octets"
        else
          let len = ref 0 in
          for i = 0 to nb - 1 do len := (!len lsl 8) lor Char.code s.[pos + 2 + i] done;
          if !len < 0x80 then Error "non-canonical DER length" else Ok (!len, pos + 2 + nb)
    in
    match hdr_res with
    | Error _ as e -> e
    | Ok (vlen, vstart) ->
        if vstart + vlen > n then Error "truncated DER value"
        else
          let next = vstart + vlen in
          Ok ({ tag; raw_start = pos; raw_len = next - pos; value = String.sub s vstart vlen }, next)

let parse_der_children s =
  let n = String.length s in
  let rec loop pos acc =
    if pos = n then Ok (List.rev acc)
    else
      match parse_der_at s pos with
      | Error _ as e -> e
      | Ok (node, next) -> loop next (node :: acc)
  in
  loop 0 []

let der_uint_bytes node =
  if node.tag <> 0x02 then Error "expected DER INTEGER"
  else
    let v = node.value in
    let n = String.length v in
    if n = 0 then Error "empty DER INTEGER"
    else if (Char.code v.[0] land 0x80) <> 0 then Error "negative DER INTEGER"
    else if Char.code v.[0] = 0 && n > 1 then Ok (String.sub v 1 (n - 1))
    else Ok v
