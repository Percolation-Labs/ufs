(* Pure-OCaml SHA-256, HMAC-SHA256, Base64url, and UF-compatible HS256 JWT
   verification/signing with zero external dependencies. *)

open Http_json

let k256 = [|
  0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
  0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
  0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl; 0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
  0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
  0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
  0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
  0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
  0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l; 0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
|]

let rotr x n = Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))

let sha256_bytes msg =
  let len = String.length msg in
  let bit_len = Int64.mul (Int64.of_int len) 8L in
  let pad_len = ((len + 9 + 63) / 64) * 64 in
  let b = Bytes.make pad_len '\x00' in
  Bytes.blit_string msg 0 b 0 len;
  Bytes.set b len '\x80';
  Bytes.set_int64_be b (pad_len - 8) bit_len;
  let h0 = ref 0x6a09e667l and h1 = ref 0xbb67ae85l and h2 = ref 0x3c6ef372l and h3 = ref 0xa54ff53al in
  let h4 = ref 0x510e527fl and h5 = ref 0x9b05688cl and h6 = ref 0x1f83d9abl and h7 = ref 0x5be0cd19l in
  let w = Array.make 64 0l in
  let open Int32 in
  for blk = 0 to (pad_len / 64) - 1 do
    let off = blk * 64 in
    for i = 0 to 15 do w.(i) <- Bytes.get_int32_be b (off + (i * 4)) done;
    for i = 16 to 63 do
      let s0 = logxor (logxor (rotr w.(i - 15) 7) (rotr w.(i - 15) 18)) (shift_right_logical w.(i - 15) 3) in
      let s1 = logxor (logxor (rotr w.(i - 2) 17) (rotr w.(i - 2) 19)) (shift_right_logical w.(i - 2) 10) in
      w.(i) <- add (add (add w.(i - 16) s0) w.(i - 7)) s1
    done;
    let a = ref !h0 and bb = ref !h1 and c = ref !h2 and d = ref !h3 in
    let e = ref !h4 and f = ref !h5 and g = ref !h6 and h = ref !h7 in
    for i = 0 to 63 do
      let s1 = logxor (logxor (rotr !e 6) (rotr !e 11)) (rotr !e 25) in
      let ch = logxor (logand !e !f) (logand (lognot !e) !g) in
      let t1 = add (add (add (add !h s1) ch) k256.(i)) w.(i) in
      let s0 = logxor (logxor (rotr !a 2) (rotr !a 13)) (rotr !a 22) in
      let maj = logxor (logxor (logand !a !bb) (logand !a !c)) (logand !bb !c) in
      let t2 = add s0 maj in
      h := !g; g := !f; f := !e; e := add !d t1;
      d := !c; c := !bb; bb := !a; a := add t1 t2
    done;
    h0 := add !h0 !a; h1 := add !h1 !bb; h2 := add !h2 !c; h3 := add !h3 !d;
    h4 := add !h4 !e; h5 := add !h5 !f; h6 := add !h6 !g; h7 := add !h7 !h
  done;
  let out = Bytes.create 32 in
  List.iteri (fun i r -> Bytes.set_int32_be out (i * 4) !r) [ h0; h1; h2; h3; h4; h5; h6; h7 ];
  Bytes.unsafe_to_string out

let hmac_sha256 ~key msg =
  let k = if String.length key > 64 then sha256_bytes key else key in
  let block = Bytes.make 64 '\x00' in
  Bytes.blit_string k 0 block 0 (String.length k);
  let ipad = Bytes.init 64 (fun i -> Char.chr (Char.code (Bytes.get block i) lxor 0x36)) in
  let opad = Bytes.init 64 (fun i -> Char.chr (Char.code (Bytes.get block i) lxor 0x5c)) in
  let inner = sha256_bytes (Bytes.unsafe_to_string ipad ^ msg) in
  sha256_bytes (Bytes.unsafe_to_string opad ^ inner)

let const_time_eq a b =
  let la = String.length a and lb = String.length b in
  if la <> lb then false
  else
    let diff = ref 0 in
    for i = 0 to la - 1 do diff := !diff lor (Char.code a.[i] lxor Char.code b.[i]) done;
    !diff = 0

let b64_alpha = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

let base64url_encode s =
  let n = String.length s and b = Buffer.create (((String.length s * 4) / 3) + 4) in
  let rec loop i =
    if i >= n then ()
    else
      let b0 = Char.code s.[i] in
      let b1 = if i + 1 < n then Char.code s.[i + 1] else 0 in
      let b2 = if i + 2 < n then Char.code s.[i + 2] else 0 in
      Buffer.add_char b b64_alpha.[b0 lsr 2];
      Buffer.add_char b b64_alpha.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
      if i + 1 < n then Buffer.add_char b b64_alpha.[((b1 land 15) lsl 2) lor (b2 lsr 6)];
      if i + 2 < n then Buffer.add_char b b64_alpha.[b2 land 63];
      loop (i + 3)
  in
  loop 0;
  Buffer.contents b

let b64_val = function
  | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
  | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
  | '-' -> 62 | '_' -> 63 | _ -> -1

let base64url_decode s =
  let n = String.length s in
  if n mod 4 = 1 then Error "invalid base64url length"
  else
    let b = Buffer.create ((n * 3) / 4) in
    let rec loop i =
      if i >= n then Ok (Buffer.contents b)
      else
        let v0 = b64_val s.[i] and v1 = b64_val s.[i + 1] in
        if v0 < 0 || v1 < 0 then Error "invalid base64url character"
        else (
          Buffer.add_char b (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
          if i + 2 < n then (
            let v2 = b64_val s.[i + 2] in
            if v2 < 0 then Error "invalid base64url character"
            else (
              Buffer.add_char b (Char.chr (((v1 land 15) lsl 4) lor (v2 lsr 2)));
              if i + 3 < n then (
                let v3 = b64_val s.[i + 3] in
                if v3 < 0 then Error "invalid base64url character"
                else (Buffer.add_char b (Char.chr (((v2 land 3) lsl 6) lor v3)); loop (i + 4)))
              else if v2 land 3 <> 0 then Error "non-canonical base64url padding"
              else Ok (Buffer.contents b)))
          else if v1 land 15 <> 0 then Error "non-canonical base64url padding"
          else Ok (Buffer.contents b))
    in
    loop 0

let hex_of_bytes s =
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf b "%02x" (Char.code c)) s;
  Buffer.contents b

type actor = { subject : string; scopes : string list; expires : int64 }

let has_unique_keys fields =
  let keys = List.map fst fields in
  List.length keys = List.length (List.sort_uniq String.compare keys)

let extract_int64 = function
  | JInt n -> Some n
  | JFloat f when Float.is_finite f && Float.trunc f = f && f >= -9.0e18 && f <= 9.0e18 ->
      Some (Int64.of_float f)
  | _ -> None

let validate_claims ~issuer ~audience ~scope_claim ~now payload =
  match payload with
  | JObject fields when has_unique_keys fields -> (
      let str k = match List.assoc_opt k fields with Some (JString s) -> Some s | _ -> None in
      let auds = match List.assoc_opt "aud" fields with
        | Some (JString s) -> [ s ]
        | Some (JArray xs) -> List.filter_map (function JString s -> Some s | _ -> None) xs
        | _ -> []
      in
      let scopes = match List.assoc_opt scope_claim fields with
        | Some (JString s) -> String.split_on_char ' ' s |> List.filter (fun x -> x <> "")
        | Some (JArray xs) -> List.filter_map (function JString s when s <> "" -> Some s | _ -> None) xs
        | _ -> []
      in
      let active = match List.assoc_opt "nbf" fields with
        | None -> true
        | Some v -> (match extract_int64 v with Some n -> n <= now | None -> false)
      in
      match (str "iss", str "sub", Option.bind (List.assoc_opt "exp" fields) extract_int64) with
      | Some iss, Some sub, Some exp
        when iss = issuer && List.mem audience auds && String.trim sub <> "" && active && exp > now ->
          Ok { subject = sub; scopes = List.sort_uniq String.compare scopes; expires = exp }
      | _ -> Error "JWT claims rejected")
  | _ -> Error "JWT payload must be a JSON object with unique keys"

let verify_hs256 ~secret ~issuer ~audience ?(scope_claim = "scope") ?(now = Int64.of_float (Unix.time ())) token =
  if String.length secret < 32 then Error "HS256 secret must be at least 32 bytes"
  else if String.length token > 16384 then Error "token too large"
  else
    match String.split_on_char '.' token with
    | [ h_b64; p_b64; s_b64 ] -> (
        match (base64url_decode h_b64, base64url_decode p_b64, base64url_decode s_b64) with
        | Ok h_raw, Ok p_raw, Ok sig_raw -> (
            match (Json_parser.parse h_raw, Json_parser.parse p_raw) with
            | Ok (JObject hf), Ok payload when has_unique_keys hf ->
                let alg_ok = List.assoc_opt "alg" hf = Some (JString "HS256") in
                let safe_hdr =
                  List.for_all (fun k -> List.assoc_opt k hf = None) [ "crit"; "jwk"; "jku"; "x5u" ]
                in
                if not (alg_ok && safe_hdr) then Error "unsupported JWT header"
                else
                  let expected = hmac_sha256 ~key:secret (h_b64 ^ "." ^ p_b64) in
                  if not (const_time_eq expected sig_raw) then Error "invalid JWT signature"
                  else validate_claims ~issuer ~audience ~scope_claim ~now payload
            | _ -> Error "malformed JWT JSON")
        | _ -> Error "malformed JWT base64url")
    | _ -> Error "malformed JWT segments"

let sign_hs256 ~secret ~issuer ~audience ~subject ~scopes ~ttl_s ?(now = Int64.of_float (Unix.time ())) () =
  if String.length secret < 32 then Error "HS256 secret must be at least 32 bytes"
  else
    let hdr = json_to_string (JObject [ ("alg", JString "HS256"); ("typ", JString "JWT") ]) in
    let exp = Int64.add now (Int64.of_int (max 1 ttl_s)) in
    let pay = json_to_string (JObject [
      ("iss", JString issuer); ("aud", JString audience); ("sub", JString subject);
      ("iat", JInt now); ("nbf", JInt now); ("exp", JInt exp);
      ("scope", JString (String.concat " " scopes)) ]) in
    let signing_input = base64url_encode hdr ^ "." ^ base64url_encode pay in
    let sig_b64 = base64url_encode (hmac_sha256 ~key:secret signing_input) in
    Ok (signing_input ^ "." ^ sig_b64)
