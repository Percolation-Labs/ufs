(* Pure-OCaml X.509 v3 certificate & RSA key parser with SPIFFE SAN validation. *)

open Crypto_rsa

let ( let* ) = Result.bind

type rsa_pub = { n : string; e : string }
type rsa_priv = { n : string; d : string }

type cert = {
  raw_der : string;
  tbs_der : string;
  sig_bytes : string;
  sig_alg_oid : string;
  not_before : int64;
  not_after : int64;
  is_ca : bool;
  san_uris : string list;
  pub : rsa_pub;
}

let oid_rsa_encryption = "1.2.840.113549.1.1.1"
let oid_sha256_rsa = "1.2.840.113549.1.1.11"
let oid_basic_constraints_der = "\x55\x1d\x13"
let oid_san_der = "\x55\x1d\x11"
let spiffe_prefix = "spiffe://recollect/cluster/"

let spiffe_uri ~lineage ~node_id =
  spiffe_prefix ^ lineage ^ "/node/" ^ Int64.to_string node_id

let parse_spiffe_uri uri =
  let plen = String.length spiffe_prefix in
  if not (String.starts_with ~prefix:spiffe_prefix uri) then None
  else
    match String.split_on_char '/' (String.sub uri plen (String.length uri - plen)) with
    | [ lineage; "node"; id_str ] when lineage <> "" && id_str <> "" -> (
        match Int64.of_string_opt id_str with
        | Some id when id > 0L && Int64.to_string id = id_str -> Some (lineage, id)
        | _ -> None)
    | _ -> None

let decode_oid s =
  let n = String.length s in
  if n = 0 then Error "empty OID"
  else
    let b0 = Char.code s.[0] in
    let first = min 2 (b0 / 40) in
    let parts = ref [ string_of_int (b0 - (first * 40)); string_of_int first ] in
    let rec loop i =
      if i >= n then Ok (String.concat "." (List.rev !parts))
      else if Char.code s.[i] = 0x80 then Error "non-canonical OID sub-id"
      else
        let rec sub j acc =
          if j >= n then Error "truncated OID sub-id"
          else
            let b = Char.code s.[j] in
            let acc = (acc lsl 7) lor (b land 0x7F) in
            if b land 0x80 = 0 then (parts := string_of_int acc :: !parts; loop (j + 1))
            else sub (j + 1) acc
        in
        sub i 0
    in
    loop 1

let parse_digits s off len =
  let rec loop i acc =
    if i = len then Some acc
    else
      let c = s.[off + i] in
      if c >= '0' && c <= '9' then loop (i + 1) ((acc * 10) + (Char.code c - 48)) else None
  in
  if off + len > String.length s then None else loop 0 0

let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let max_day y = function
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap y then 29 else 28
  | _ -> 0

let days_from_civil ~y ~m ~d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = (((153 * (m + if m > 2 then -3 else 9)) + 2) / 5) + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let parse_asn1_time node =
  let v = node.value in
  let p = parse_digits v in
  let parsed =
    match node.tag with
    | 0x17 when String.length v = 13 && v.[12] = 'Z' -> (
        match (p 0 2, p 2 2, p 4 2, p 6 2, p 8 2, p 10 2) with
        | Some yy, Some m, Some d, Some hh, Some mm, Some ss ->
            Some ((if yy >= 50 then 1900 + yy else 2000 + yy), m, d, hh, mm, ss)
        | _ -> None)
    | 0x18 when String.length v = 15 && v.[14] = 'Z' -> (
        match (p 0 4, p 4 2, p 6 2, p 8 2, p 10 2, p 12 2) with
        | Some y, Some m, Some d, Some hh, Some mm, Some ss -> Some (y, m, d, hh, mm, ss)
        | _ -> None)
    | _ -> None
  in
  match parsed with
  | Some (y, m, d, hh, mm, ss)
    when m >= 1 && m <= 12 && d >= 1 && d <= max_day y m && hh <= 23 && mm <= 59 && ss <= 59 ->
      let days = days_from_civil ~y ~m ~d in
      Ok Int64.(add (mul (of_int days) 86400L) (of_int ((hh * 3600) + (mm * 60) + ss)))
  | _ -> Error "invalid X.509 time encoding"

let parse_single_der s =
  let* node, next = parse_der_at s 0 in
  if next <> String.length s then Error "trailing DER bytes" else Ok node

let expect_seq msg s =
  let* node = parse_single_der s in
  if node.tag <> 0x30 then Error msg else parse_der_children node.value

let parse_alg_oid node =
  if node.tag <> 0x30 then Error "expected AlgorithmIdentifier SEQUENCE"
  else
    let* xs = parse_der_children node.value in
    match xs with
    | { tag = 0x06; value; _ } :: _ -> decode_oid value
    | _ -> Error "missing AlgorithmIdentifier OID"

let bit_string_bytes node =
  if node.tag <> 0x03 then Error "expected DER BIT STRING"
  else if String.length node.value < 1 then Error "empty DER BIT STRING"
  else if Char.code node.value.[0] <> 0 then Error "non-zero BIT STRING unused bits"
  else Ok (String.sub node.value 1 (String.length node.value - 1))

let parse_spki node =
  if node.tag <> 0x30 then Error "expected SubjectPublicKeyInfo SEQUENCE"
  else
    let* xs = parse_der_children node.value in
    match xs with
    | [ alg; pk_bits ] ->
        let* oid = parse_alg_oid alg in
        if oid <> oid_rsa_encryption then Error ("unsupported public key algorithm: " ^ oid)
        else
          let* pk_der = bit_string_bytes pk_bits in
          let* pk_fields = expect_seq "expected RSAPublicKey SEQUENCE" pk_der in
          (match pk_fields with
          | [ n_node; e_node ] ->
              let* n = der_uint_bytes n_node in
              let* e = der_uint_bytes e_node in
              Ok { n; e }
          | _ -> Error "malformed RSAPublicKey fields")
    | _ -> Error "malformed SubjectPublicKeyInfo"

let parse_basic_constraints der =
  let* xs = expect_seq "expected BasicConstraints SEQUENCE" der in
  match xs with
  | { tag = 0x01; value = b; _ } :: _ -> Ok (String.length b = 1 && Char.code b.[0] <> 0)
  | _ -> Ok false

let parse_san_uris der =
  let* names = expect_seq "expected SubjectAltName SEQUENCE" der in
  Ok (List.filter_map (fun n -> if n.tag = 0x86 then Some n.value else None) names)

let parse_extensions ext_wrapper =
  let* exts = expect_seq "expected Extensions SEQUENCE" ext_wrapper.value in
  let rec loop is_ca uris = function
    | [] -> Ok (is_ca, List.rev uris)
    | { tag = 0x30; value = ev; _ } :: tl ->
        let* fields = parse_der_children ev in
        (match fields with
        | [ { tag = 0x06; value = oid; _ }; { tag = 0x04; value = oct; _ } ]
        | [ { tag = 0x06; value = oid; _ }; { tag = 0x01; _ }; { tag = 0x04; value = oct; _ } ] ->
            if oid = oid_basic_constraints_der then
              let* ca = parse_basic_constraints oct in
              loop ca uris tl
            else if oid = oid_san_der then
              let* xs = parse_san_uris oct in
              loop is_ca (List.rev_append xs uris) tl
            else loop is_ca uris tl
        | _ -> Error "malformed X.509 extension")
    | _ -> Error "expected X.509 Extension SEQUENCE"
  in
  loop false [] exts

let parse_cert_der raw_der =
  let* root = parse_single_der raw_der in
  if root.tag <> 0x30 then Error "expected Certificate SEQUENCE"
  else
    let* top = parse_der_children root.value in
    match top with
    | [ tbs; outer_alg; sig_bits ] when tbs.tag = 0x30 ->
        let tbs_der = String.sub root.value tbs.raw_start tbs.raw_len in
        let* sig_alg_oid = parse_alg_oid outer_alg in
        let* sig_bytes = bit_string_bytes sig_bits in
        let* tbs_fields = parse_der_children tbs.value in
        let fields = match tbs_fields with { tag = 0xA0; _ } :: tl -> tl | xs -> xs in
        (match fields with
        | serial :: inner_alg :: _issuer :: validity :: _subject :: spki :: tail
          when serial.tag = 0x02 && validity.tag = 0x30 ->
            let* inner_oid = parse_alg_oid inner_alg in
            if inner_oid <> sig_alg_oid then Error "signature algorithm mismatch"
            else
              let* val_nodes = parse_der_children validity.value in
              (match val_nodes with
              | [ nb_node; na_node ] ->
                  let* not_before = parse_asn1_time nb_node in
                  let* not_after = parse_asn1_time na_node in
                  let* pub = parse_spki spki in
                  let* is_ca, san_uris =
                    match List.find_opt (fun n -> n.tag = 0xA3) tail with
                    | None -> Ok (false, [])
                    | Some ext_node -> parse_extensions ext_node
                  in
                  Ok { raw_der; tbs_der; sig_bytes; sig_alg_oid; not_before; not_after; is_ca; san_uris; pub }
              | _ -> Error "malformed Validity fields")
        | _ -> Error "malformed TBSCertificate structure")
    | _ -> Error "malformed Certificate SEQUENCE"

let parse_cert_pem pem = let* der = decode_pem ~label:"CERTIFICATE" pem in parse_cert_der der

let parse_pkcs1_der der =
  let* xs = expect_seq "expected PKCS#1 RSAPrivateKey SEQUENCE" der in
  match xs with
  | ver :: n_node :: _e_node :: d_node :: _ when ver.tag = 0x02 ->
      let* n = der_uint_bytes n_node in
      let* d = der_uint_bytes d_node in
      Ok { n; d }
  | _ -> Error "malformed PKCS#1 RSAPrivateKey"

let parse_pkcs8_der der =
  let* xs = expect_seq "expected PKCS#8 PrivateKeyInfo SEQUENCE" der in
  match xs with
  | ver :: alg :: { tag = 0x04; value = inner; _ } :: _ when ver.tag = 0x02 ->
      let* oid = parse_alg_oid alg in
      if oid <> oid_rsa_encryption then Error ("unsupported PKCS#8 private key algorithm: " ^ oid)
      else parse_pkcs1_der inner
  | _ -> Error "malformed PKCS#8 PrivateKeyInfo"

let parse_privkey_pem pem =
  match decode_pem ~label:"PRIVATE KEY" pem with
  | Ok der -> parse_pkcs8_der der
  | Error _ -> let* der = decode_pem ~label:"RSA PRIVATE KEY" pem in parse_pkcs1_der der

let verify_peer_cert ?(now = Int64.of_float (Unix.time ())) ~ca ~expected_lineage ?expected_node_id cert =
  if not ca.is_ca then Error "CA certificate lacks BasicConstraints CA=true"
  else if cert.is_ca then Error "peer certificate must not be a CA"
  else if now < ca.not_before || now > ca.not_after then Error "CA certificate expired or not yet valid"
  else if now < cert.not_before || now > cert.not_after then Error "peer certificate expired or not yet valid"
  else if cert.sig_alg_oid <> oid_sha256_rsa then Error ("unsupported cert signature alg: " ^ cert.sig_alg_oid)
  else if not (verify_rs256 ~n:ca.pub.n ~e:ca.pub.e ~msg:cert.tbs_der ~signature:cert.sig_bytes) then
    Error "peer certificate signature verification failed"
  else
    match List.filter_map parse_spiffe_uri cert.san_uris with
    | [] -> Error "peer certificate missing Recollect SPIFFE SAN"
    | [ (lin, nid) ] ->
        if lin <> expected_lineage then Error ("SPIFFE lineage mismatch: " ^ lin)
        else (
          match expected_node_id with
          | Some exp when exp <> nid ->
              Error (Printf.sprintf "SPIFFE node_id mismatch: got %Ld expected %Ld" nid exp)
          | _ -> Ok nid)
    | _ -> Error "peer certificate has ambiguous multiple Recollect SPIFFE SANs"
