(* Mutual X.509 + RFC 3526 Group 14 Ephemeral DH + ChaCha20/HMAC-SHA256
   authenticated encrypted framing for Raft peer sockets (pure OCaml 5 stdlib). *)

let ( let* ) = Result.bind
let map_err prefix = Result.map_error (fun e -> prefix ^ e)

type config = { ca : Raft_x509.cert; cert : Raft_x509.cert; key : Raft_x509.rsa_priv; lineage : string; self_id : int64 }
type dir_keys = { enc : string; mac : string; mutable seq : int64 }
type enc_state = { fd : Unix.file_descr; peer_id : int64; tx : dir_keys; rx : dir_keys }
type channel = Plain of Unix.file_descr | Encrypted of enc_state

let hs_magic = "RMT1"
let frame_magic = "RSE1"
let max_hs_bytes = 65536

let bytes_of_hex h =
  let n = String.length h / 2 in
  let out = Bytes.create n in
  let hv c = match c with '0'..'9' -> Char.code c - 48 | 'A'..'F' -> Char.code c - 55 | _ -> Char.code c - 87 in
  for i = 0 to n - 1 do Bytes.set out i (Char.chr ((hv h.[i * 2] lsl 4) lor hv h.[(i * 2) + 1])) done;
  Bytes.unsafe_to_string out

(* RFC 3526 Group 14: 2048-bit MODP safe prime p, generator g = 2. *)
let dh_p =
  bytes_of_hex
    ("FFFFFFFFFFFFFFFFC90FDAA22168C234C4C6628B80DC1CD129024E088A67CC74020BBEA63B139B22514A08798E3404DDEF9519B3CD3A431B302B0A6DF25F1437" ^
     "4FE1356D6D51C245E485B576625E7EC6F44C42E9A637ED6B0BFF5CB6F406B7EDEE386BFB5A899FA5AE9F24117C4B1FE649286651ECE45B3DC2007CB8A163BF05" ^
     "98DA48361C55D39A69163FA8FD24CF5F83655D23DCA3AD961C62F356208552BB9ED529077096966D670C354E4ABC9804F1746C08CA18217C32905E462E36CE3B" ^
     "E39E772C180E86039B2783A2EC07A28FB5C55DF06F4C52C9DE2BCBF6955817183995497CEA956AE515D2261898FA051015728E5A8AACAA68FFFFFFFFFFFFFFFF")

let dh_min = String.make 255 '\x00' ^ "\x02"
let dh_max = String.sub dh_p 0 255 ^ "\xfd"

let random_bytes n =
  let buf = Bytes.create n and fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      let rec loop off rem =
        if rem > 0 then
          match Unix.read fd buf off rem with
          | k when k > 0 -> loop (off + k) (rem - k)
          | _ -> failwith "short read from /dev/urandom"
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop off rem
      in
      loop 0 n);
  Bytes.unsafe_to_string buf

let dh_keypair () =
  let x = Bytes.of_string (random_bytes 32) in
  Bytes.set x 0 (Char.chr (Char.code (Bytes.get x 0) lor 0x80));
  Bytes.set x 31 (Char.chr (Char.code (Bytes.get x 31) land 0xFE));
  let priv = Bytes.unsafe_to_string x in
  Result.map (fun pub -> (priv, pub)) (Crypto_rsa.mod_pow ~base:"\x02" ~exp:priv ~modulus:dh_p)

let dh_shared ~priv ~peer_pub =
  if String.length peer_pub <> 256 || String.compare peer_pub dh_min < 0 || String.compare peer_pub dh_max > 0 then
    Error "invalid peer DH public value"
  else Crypto_rsa.mod_pow ~base:peer_pub ~exp:priv ~modulus:dh_p

let hkdf_expand ~prk ~info ~len =
  let b = Buffer.create (len + 32) in
  let rec loop i prev =
    if Buffer.length b >= len then String.sub (Buffer.contents b) 0 len
    else
      let t = Grant_jwt.hmac_sha256 ~key:prk (prev ^ info ^ String.make 1 (Char.chr i)) in
      Buffer.add_string b t;
      loop (i + 1) t
  in
  loop 1 ""

(* RFC 8439 ChaCha20 stream cipher *)
let rotl32 x n = Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))

let qr s a b c d =
  let open Int32 in
  s.(a) <- add s.(a) s.(b); s.(d) <- rotl32 (logxor s.(d) s.(a)) 16;
  s.(c) <- add s.(c) s.(d); s.(b) <- rotl32 (logxor s.(b) s.(c)) 12;
  s.(a) <- add s.(a) s.(b); s.(d) <- rotl32 (logxor s.(d) s.(a)) 8;
  s.(c) <- add s.(c) s.(d); s.(b) <- rotl32 (logxor s.(b) s.(c)) 7

let chacha20_block key counter nonce =
  let g s i = String.get_int32_le s (i * 4) in
  let st = [|
    0x61707865l; 0x3320646el; 0x79622d32l; 0x6b206574l;
    g key 0; g key 1; g key 2; g key 3; g key 4; g key 5; g key 6; g key 7;
    counter; g nonce 0; g nonce 1; g nonce 2;
  |] in
  let w = Array.copy st in
  for _ = 1 to 10 do
    qr w 0 4 8 12; qr w 1 5 9 13; qr w 2 6 10 14; qr w 3 7 11 15;
    qr w 0 5 10 15; qr w 1 6 11 12; qr w 2 7 8 13; qr w 3 4 9 14
  done;
  let out = Bytes.create 64 in
  for i = 0 to 15 do Bytes.set_int32_le out (i * 4) (Int32.add w.(i) st.(i)) done;
  out

let chacha20_xor ~key ~seq data =
  let nonce_b = Bytes.make 12 '\x00' in
  Bytes.set_int64_be nonce_b 4 seq;
  let nonce = Bytes.unsafe_to_string nonce_b and n = String.length data in
  let out = Bytes.create n in
  let rec loop off ctr =
    if off < n then (
      let ks = chacha20_block key ctr nonce and chunk = min 64 (n - off) in
      for i = 0 to chunk - 1 do
        Bytes.set out (off + i) (Char.chr (Char.code data.[off + i] lxor Char.code (Bytes.get ks i)))
      done;
      loop (off + chunk) (Int32.succ ctr))
  in
  loop 0 1l;
  Bytes.unsafe_to_string out

let read_file_str path =
  try Ok (In_channel.with_open_bin path In_channel.input_all) with Sys_error msg -> Error msg

let load_config ~ca_path ~cert_path ~key_path ~lineage ~self_id =
  let* ca_pem = read_file_str ca_path in
  let* cert_pem = read_file_str cert_path in
  let* key_pem = read_file_str key_path in
  let* ca = Raft_x509.parse_cert_pem ca_pem in
  let* cert = Raft_x509.parse_cert_pem cert_pem in
  let* key = Raft_x509.parse_privkey_pem key_pem in
  let* _ = map_err "self certificate validation failed: "
      (Raft_x509.verify_peer_cert ~ca ~expected_lineage:lineage ~expected_node_id:self_id cert) in
  let* sig_b = map_err "self private key check failed: "
      (Crypto_rsa.sign_rs256 ~n:key.n ~d:key.d ~msg:"RMT1-SELF-CHECK") in
  if Crypto_rsa.verify_rs256 ~n:cert.pub.n ~e:cert.pub.e ~msg:"RMT1-SELF-CHECK" ~signature:sig_b then
    Ok { ca; cert; key; lineage; self_id }
  else Error "private key does not match node certificate"

let peer_node_id = function Plain _ -> None | Encrypted s -> Some s.peer_id
let fd = function Plain fd -> fd | Encrypted s -> s.fd
let wrap_plain fd = Plain fd

let put_u32 b v = let t = Bytes.create 4 in Bytes.set_int32_be t 0 (Int32.of_int v); Buffer.add_bytes b t
let put_u64 b v = let t = Bytes.create 8 in Bytes.set_int64_be t 0 v; Buffer.add_bytes b t
let put_s b s = put_u32 b (String.length s); Buffer.add_string b s

let send_hs_msg sock body =
  let len = String.length body in
  let buf = Bytes.create (4 + len) in
  Bytes.set_int32_be buf 0 (Int32.of_int len);
  Bytes.blit_string body 0 buf 4 len;
  Raft_transport_wire.write_all sock buf 0 (4 + len)

let recv_hs_msg sock =
  let hdr = Bytes.create 4 in
  if not (Raft_transport_wire.read_exact sock hdr 0 4) then Error "handshake eof"
  else
    let len = Int32.to_int (Bytes.get_int32_be hdr 0) in
    if len <= 0 || len > max_hs_bytes then Error "invalid handshake message length"
    else
      let body = Bytes.create len in
      if not (Raft_transport_wire.read_exact sock body 0 len) then Error "truncated handshake message"
      else Ok (Bytes.unsafe_to_string body)

let encode_hello ~nonce ~dh_pub ~cert_der ?sig_bytes () =
  let b = Buffer.create (320 + String.length cert_der) in
  Buffer.add_string b hs_magic; Buffer.add_string b nonce; Buffer.add_string b dh_pub; put_s b cert_der;
  Option.iter (put_s b) sig_bytes;
  Buffer.contents b

let decode_hello ~has_sig raw =
  let n = String.length raw in
  if n < 296 || String.sub raw 0 4 <> hs_magic then Error "invalid handshake hello header"
  else
    let nonce = String.sub raw 4 32 and dh_pub = String.sub raw 36 256 in
    let clen = Int32.to_int (String.get_int32_be raw 292) in
    if clen <= 0 || 296 + clen > n then Error "invalid handshake cert length"
    else
      let cert_der = String.sub raw 296 clen and pos = 296 + clen in
      if not has_sig then
        if pos <> n then Error "trailing bytes in client hello" else Ok (nonce, dh_pub, cert_der, "")
      else if pos + 4 > n then Error "missing server signature"
      else
        let slen = Int32.to_int (String.get_int32_be raw pos) in
        if slen <= 0 || pos + 4 + slen <> n then Error "invalid server signature length"
        else Ok (nonce, dh_pub, cert_der, String.sub raw (pos + 4) slen)

let build_transcript ~role ~lineage ~self_id ~peer_id ~c_nonce ~s_nonce ~c_pub ~s_pub ~c_cert_der ~s_cert_der =
  let b = Buffer.create 640 in
  Buffer.add_string b hs_magic; Buffer.add_string b role; put_s b lineage;
  put_u64 b self_id; put_u64 b peer_id; Buffer.add_string b c_nonce; Buffer.add_string b s_nonce;
  Buffer.add_string b c_pub; Buffer.add_string b s_pub;
  Buffer.add_string b (Grant_jwt.sha256_bytes c_cert_der);
  Buffer.add_string b (Grant_jwt.sha256_bytes s_cert_der);
  Buffer.contents b

let derive_session ~shared ~lineage ~c_id ~s_id ~c_nonce ~s_nonce ~c_pub ~s_pub =
  let b = Buffer.create 600 in
  Buffer.add_string b "RMT1-KEYS"; put_s b lineage; put_u64 b c_id; put_u64 b s_id;
  Buffer.add_string b c_nonce; Buffer.add_string b s_nonce; Buffer.add_string b c_pub; Buffer.add_string b s_pub;
  let prk = Grant_jwt.hmac_sha256 ~key:(Grant_jwt.sha256_bytes (Buffer.contents b)) shared in
  let km = hkdf_expand ~prk ~info:"RMT1-SESSION-KEYS" ~len:128 in
  ({ enc = String.sub km 0 32; mac = String.sub km 32 32; seq = 0L },
   { enc = String.sub km 64 32; mac = String.sub km 96 32; seq = 0L })

let wrap_io f =
  try f () with Failure msg -> Error msg | Unix.Unix_error (e, fn, _) -> Error (fn ^ ": " ^ Unix.error_message e)

let handshake_client cfg ~expected_peer_id sock =
  wrap_io (fun () ->
      let c_nonce = random_bytes 32 in
      let* c_priv, c_pub = dh_keypair () in
      send_hs_msg sock (encode_hello ~nonce:c_nonce ~dh_pub:c_pub ~cert_der:cfg.cert.raw_der ());
      let* raw_s = recv_hs_msg sock in
      let* s_nonce, s_pub, s_cert_der, s_sig = decode_hello ~has_sig:true raw_s in
      let* s_cert = Raft_x509.parse_cert_der s_cert_der in
      let* s_id = map_err "server cert rejected: "
          (Raft_x509.verify_peer_cert ~ca:cfg.ca ~expected_lineage:cfg.lineage ~expected_node_id:expected_peer_id s_cert) in
      let s_tr = build_transcript ~role:"S" ~lineage:cfg.lineage ~self_id:s_id ~peer_id:cfg.self_id
          ~c_nonce ~s_nonce ~c_pub ~s_pub ~c_cert_der:cfg.cert.raw_der ~s_cert_der in
      if not (Crypto_rsa.verify_rs256 ~n:s_cert.pub.n ~e:s_cert.pub.e ~msg:s_tr ~signature:s_sig) then
        Error "server handshake signature verification failed"
      else
        let c_tr = build_transcript ~role:"C" ~lineage:cfg.lineage ~self_id:cfg.self_id ~peer_id:s_id
            ~c_nonce ~s_nonce ~c_pub ~s_pub ~c_cert_der:cfg.cert.raw_der ~s_cert_der in
        let* c_sig = Crypto_rsa.sign_rs256 ~n:cfg.key.n ~d:cfg.key.d ~msg:c_tr in
        let* shared = dh_shared ~priv:c_priv ~peer_pub:s_pub in
        let fin = Buffer.create (8 + String.length c_sig) in
        Buffer.add_string fin hs_magic; put_s fin c_sig;
        send_hs_msg sock (Buffer.contents fin);
        let c2s, s2c = derive_session ~shared ~lineage:cfg.lineage ~c_id:cfg.self_id ~s_id ~c_nonce ~s_nonce ~c_pub ~s_pub in
        Ok (Encrypted { fd = sock; peer_id = s_id; tx = c2s; rx = s2c }))

let handshake_server cfg sock =
  wrap_io (fun () ->
      let* raw_c = recv_hs_msg sock in
      let* c_nonce, c_pub, c_cert_der, _ = decode_hello ~has_sig:false raw_c in
      let* c_cert = Raft_x509.parse_cert_der c_cert_der in
      let* c_id = map_err "client cert rejected: "
          (Raft_x509.verify_peer_cert ~ca:cfg.ca ~expected_lineage:cfg.lineage c_cert) in
      let s_nonce = random_bytes 32 in
      let* s_priv, s_pub = dh_keypair () in
      let* shared = dh_shared ~priv:s_priv ~peer_pub:c_pub in
      let s_tr = build_transcript ~role:"S" ~lineage:cfg.lineage ~self_id:cfg.self_id ~peer_id:c_id
          ~c_nonce ~s_nonce ~c_pub ~s_pub ~c_cert_der ~s_cert_der:cfg.cert.raw_der in
      let* s_sig = Crypto_rsa.sign_rs256 ~n:cfg.key.n ~d:cfg.key.d ~msg:s_tr in
      send_hs_msg sock (encode_hello ~nonce:s_nonce ~dh_pub:s_pub ~cert_der:cfg.cert.raw_der ~sig_bytes:s_sig ());
      let* fin = recv_hs_msg sock in
      let n = String.length fin in
      if n < 8 || String.sub fin 0 4 <> hs_magic then Error "invalid client finish"
      else
        let slen = Int32.to_int (String.get_int32_be fin 4) in
        if slen <= 0 || 8 + slen <> n then Error "invalid client signature length"
        else
          let c_sig = String.sub fin 8 slen in
          let c_tr = build_transcript ~role:"C" ~lineage:cfg.lineage ~self_id:c_id ~peer_id:cfg.self_id
              ~c_nonce ~s_nonce ~c_pub ~s_pub ~c_cert_der ~s_cert_der:cfg.cert.raw_der in
          if not (Crypto_rsa.verify_rs256 ~n:c_cert.pub.n ~e:c_cert.pub.e ~msg:c_tr ~signature:c_sig) then
            Error "client handshake signature verification failed"
          else
            let c2s, s2c = derive_session ~shared ~lineage:cfg.lineage ~c_id ~s_id:cfg.self_id ~c_nonce ~s_nonce ~c_pub ~s_pub in
            Ok (Encrypted { fd = sock; peer_id = c_id; tx = s2c; rx = c2s }))

let write_frame ch ~tag payload =
  match ch with
  | Plain sock -> Raft_transport_wire.write_frame sock ~tag payload
  | Encrypted s ->
      let len = String.length payload in
      if len > Raft_transport_wire.max_frame_bytes then invalid_arg "raft peer frame too large";
      if s.tx.seq = Int64.max_int then failwith "raft peer tx sequence overflow";
      let seq = s.tx.seq and ct = chacha20_xor ~key:s.tx.enc ~seq:s.tx.seq payload in
      let buf = Bytes.create (17 + len + 32) in
      Bytes.blit_string frame_magic 0 buf 0 4; Bytes.set_int64_be buf 4 seq;
      Bytes.set_uint8 buf 12 tag; Bytes.set_int32_be buf 13 (Int32.of_int len);
      Bytes.blit_string ct 0 buf 17 len;
      let mac = Grant_jwt.hmac_sha256 ~key:s.tx.mac (Bytes.sub_string buf 0 (17 + len)) in
      Bytes.blit_string mac 0 buf (17 + len) 32;
      Raft_transport_wire.write_all s.fd buf 0 (Bytes.length buf);
      s.tx.seq <- Int64.succ seq

let read_frame ch =
  match ch with
  | Plain sock -> Raft_transport_wire.read_frame sock
  | Encrypted s ->
      let hdr = Bytes.create 17 in
      if not (Raft_transport_wire.read_exact s.fd hdr 0 17) then Error "eof"
      else if Bytes.sub_string hdr 0 4 <> frame_magic then Error "invalid encrypted frame magic"
      else
        let seq = Bytes.get_int64_be hdr 4 and tag = Bytes.get_uint8 hdr 12 in
        let len = Int32.to_int (Bytes.get_int32_be hdr 13) in
        if s.rx.seq = Int64.max_int then Error "encrypted frame sequence overflow"
        else if seq <> s.rx.seq then Error "encrypted frame sequence mismatch"
        else if len < 0 || len > Raft_transport_wire.max_frame_bytes then Error "invalid encrypted frame length"
        else
          let body = Bytes.create (len + 32) in
          if not (Raft_transport_wire.read_exact s.fd body 0 (len + 32)) then Error "truncated encrypted frame"
          else
            let ct = Bytes.sub_string body 0 len and got_mac = Bytes.sub_string body len 32 in
            let exp_mac = Grant_jwt.hmac_sha256 ~key:s.rx.mac (Bytes.to_string hdr ^ ct) in
            if not (Grant_jwt.const_time_eq exp_mac got_mac) then Error "encrypted frame MAC mismatch"
            else (s.rx.seq <- Int64.succ seq; Ok (tag, chacha20_xor ~key:s.rx.enc ~seq ct))
