open Recollect
open Http_json

let ok = function Ok x -> x | Error e -> failwith e
let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> failwith ("missing string " ^ k)
let jint k j = match jfield k j with Some (JInt n) -> Int64.to_int n | _ -> failwith ("missing int " ^ k)
let jfloat k j = match jfield k j with Some (JFloat f) -> f | Some (JInt n) -> Int64.to_float n | _ -> failwith ("missing float " ^ k)
let jarr k j = match jfield k j with Some (JArray xs) -> xs | _ -> failwith ("missing array " ^ k)

let jvec arr = JArray (Array.to_list (Array.map (fun f -> JFloat f) arr))

(* Deterministic 256-dim semantic basis vectors: axis a=0..3 represent distinct concepts *)
let basis_vec ?(dims = 256) axis =
  Array.init dims (fun i ->
      let bucket = i / (dims / 4) in
      if bucket = axis then 1.0 +. (0.05 *. sin (float_of_int i))
      else 0.02 *. cos (float_of_int (i + axis)))

let mix_vec a wa b wb =
  Array.init (Array.length a) (fun i -> (wa *. a.(i)) +. (wb *. b.(i)))

let append store ~id ~valid_from ~entity_type ~key ?(kind = Frame.Live) ?(refs = []) payload =
  let input : Disk_store.append_input =
    {
      request_id = id; commit_ts_ms = valid_from; valid_from_ms = valid_from;
      valid_to_ms = None; entity_type; key; kind; schema = "vec.test@1";
      author = "tester"; basis = []; refs; payload;
    }
  in
  match Disk_store.append store input with
  | Disk_store.Committed r -> (r.lsn, r.rev)
  | _ -> failwith ("append failed: " ^ id)

let ref_to kind target_type target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = "main"; target_type; target_key; target_rev = None }

let http ?auth ?(headers = []) ?(body = "") store vectors meth path =
  let req : Http_server.request = { meth; path; query = []; headers; body } in
  let resp = Http_server.handle_request ?auth ~vectors store req in
  (resp.status, ok (Json_parser.parse resp.body))

let with_temp_dir f =
  let dir = Filename.temp_file "ufs-vec-test-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  Fun.protect
    ~finally:(fun () ->
      Array.iter (fun n -> Unix.unlink (Filename.concat dir n)) (Sys.readdir dir);
      Unix.rmdir dir)
    (fun () -> f dir)

let write_all path data = Out_channel.with_open_bin path (fun oc -> output_string oc data)
let read_all path = In_channel.with_open_bin path In_channel.input_all

let test_binary_sidecar dir store vpath vectors v_tls v_cache v_billing v_auth (l_tls, r_tls) (l_cache, r_cache) t3_lsn =
  let raw_bin = read_all vpath in
  check (String.starts_with ~prefix:"VBIN" raw_bin) "vectors.rcl uses VBIN binary framing";
  let q_body = json_to_string (JObject [ ("model_id", JString "matryoshka-256"); ("vector", jvec v_tls);
    ("known_at", JInt t3_lsn); ("valid_at", JInt 2500L); ("k", JInt 5L) ]) in
  let scores j = List.map (fun m -> (jstr "key" m, jfloat "score" m)) (jarr "matches" j) in
  let _, orig_j = http store vectors "POST" "/v1/index/search" ~body:q_body in
  let orig_hits = scores orig_j and orig_spaces = Vector_index.spaces vectors in
  let reloaded = Vector_index.create ~path:vpath () in
  let _, rel_j = http store reloaded "POST" "/v1/index/search" ~body:q_body in
  check (Vector_index.spaces reloaded = orig_spaces && scores rel_j = orig_hits)
    "binary sidecar reload preserves spaces, indexed_up_to_lsn, and exact search scores";
  let signs = Vector_codec.deterministic_signs ~model_id:"matryoshka-256" ~pad_dims:256 in
  let quantize v =
    let u = ok (Vector_codec.normalize v) in
    let bin = Vector_codec.encode_binary ~signs ~pad_dims:256 u and int8, scale = Vector_codec.encode_int8 u in
    { Vector_codec.bin; int8; scale }
  in
  let sample = Vector_codec.encode_entry_frame ~model_id:"matryoshka-256" ~dims:256 ~stream:"main"
      ~entity_type:"package" ~key:"torn-tail" ~rev:1L ~lsn:999L ~field:"summary" (quantize v_tls) in
  let bad_crc = Bytes.of_string sample in
  let last = Bytes.length bad_crc - 1 in
  Bytes.set bad_crc last (Char.chr (Char.code (Bytes.get bad_crc last) lxor 0xFF));
  List.iter (fun (label, tail) ->
      let p = Filename.concat dir ("torn_" ^ label ^ ".rcl") in
      write_all p (raw_bin ^ tail);
      check (Vector_index.spaces (Vector_index.create ~path:p ()) = orig_spaces) ("binary torn-tail safe: " ^ label))
    [ ("hdr", "VBIN\x00\x00"); ("body", String.sub sample 0 40);
      ("crc", Bytes.to_string bad_crc); ("len", "VBIN\x7f\xff\xff\xff\x03\x00\x00\x00\x00") ];
  let leg_path = Filename.concat dir "legacy.rcl" and bin_path = Filename.concat dir "compact.rcl" in
  let batch = List.init 16 (fun i ->
      let w = float_of_int (i + 1) /. 17.0 in
      let vector = if i = 0 then v_tls else if i = 1 then v_cache
        else if i mod 2 = 0 then mix_vec v_tls w v_billing (1.0 -. w)
        else mix_vec v_cache w v_auth (1.0 -. w) in
      let key, rev, lsn = if i = 0 then ("tls-core", r_tls, l_tls) else if i = 1 then ("redis-pool", r_cache, l_cache)
        else (Printf.sprintf "pkg-%02d" i, 1L, Int64.of_int (20 + i)) in
      { Vector_index.stream = "main"; entity_type = "package"; key; rev; lsn; field = "summary"; vector }) in
  let leg_buf = Buffer.create 12000 in
  List.iter (fun (e : Vector_index.entry_input) ->
      Buffer.add_string leg_buf (Vector_codec.encode_entry_line ~model_id:"matryoshka-256" ~dims:256 ~stream:e.stream
        ~entity_type:e.entity_type ~key:e.key ~rev:e.rev ~lsn:e.lsn ~field:e.field (quantize e.vector))) batch;
  Buffer.add_string leg_buf (Vector_codec.encode_cursor_line ~model_id:"matryoshka-256" ~dims:256 ~lsn:100L);
  write_all leg_path (Buffer.contents leg_buf);
  let bin_idx = Vector_index.create ~path:bin_path () in
  ignore (ok (Vector_index.upsert_batch bin_idx ~model_id:"matryoshka-256" ~dims:256 ~indexed_up_to_lsn:100L batch));
  let leg_size = (Unix.stat leg_path).st_size and bin_size = (Unix.stat bin_path).st_size in
  check (bin_size * 100 < leg_size * 60)
    (Printf.sprintf "binary sidecar (%d B) must be < 60%% of legacy hex (%d B)" bin_size leg_size);
  let leg_idx = Vector_index.create ~path:leg_path () and bin_rel = Vector_index.create ~path:bin_path () in
  check (Vector_index.spaces leg_idx = Vector_index.spaces bin_rel) "legacy hex and binary sidecars match";
  let _, leg_j = http store leg_idx "POST" "/v1/index/search" ~body:q_body in
  let _, bin_j = http store bin_rel "POST" "/v1/index/search" ~body:q_body in
  check (scores leg_j = scores bin_j && fst (List.hd (scores leg_j)) = "tls-core")
    "legacy hex reload matches binary reload search scores exactly";
  let extra : Vector_index.entry_input =
    { stream = "main"; entity_type = "package"; key = "pkg-mixed"; rev = 1L; lsn = 101L; field = "summary"; vector = v_auth } in
  ignore (ok (Vector_index.upsert_batch leg_idx ~model_id:"matryoshka-256" ~dims:256 ~indexed_up_to_lsn:101L [ extra ]));
  match Vector_index.spaces (Vector_index.create ~path:leg_path ()) with
  | [ s ] -> check (s.entry_count = 17 && s.indexed_up_to_lsn = 101L) "mixed legacy+binary sidecar replays all entries"
  | _ -> failwith "expected 1 space in mixed sidecar"

let run_suite dir =
  let store = ok (Disk_store.open_store ~dir ~stream:"main" ()) in
  let vpath = Filename.concat dir "vectors.rcl" in
  let vectors = Vector_index.create ~path:vpath () in
  Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let v_tls = basis_vec 0 and v_cache = basis_vec 1 and v_billing = basis_vec 2 and v_auth = basis_vec 3 in

      (* T1: hub service + 3 packages + initial decision rev=1 *)
      let l_tls, r_tls = append store ~id:"p-tls" ~valid_from:1000L ~entity_type:"package" ~key:"tls-core"
          "{\"tier\":\"crypto\",\"summary\":\"TLS handshake engine\"}" in
      let l_cache, r_cache = append store ~id:"p-cache" ~valid_from:1000L ~entity_type:"package" ~key:"redis-pool"
          "{\"tier\":\"cache\",\"summary\":\"Redis eviction pool\"}" in
      let l_bill, r_bill = append store ~id:"p-bill" ~valid_from:1000L ~entity_type:"package" ~key:"invoice-lib"
          "{\"tier\":\"billing\",\"summary\":\"Invoice tax calculator\"}" in
      let l_hub, r_hub = append store ~id:"s-hub" ~valid_from:1000L ~entity_type:"service" ~key:"checkout-api"
          ~refs:[ ref_to "depends_on" "package" "tls-core"; ref_to "depends_on" "package" "redis-pool"; ref_to "depends_on" "package" "invoice-lib" ]
          "{\"env\":\"prod\",\"summary\":\"Primary checkout gateway\"}" in
      let l_adr1, r_adr1 = append store ~id:"d-1" ~valid_from:1000L ~entity_type:"decision" ~key:"adr-014"
          "{\"status\":\"approved\",\"summary\":\"Initial cache tuning waiver\"}" in
      let t1_lsn = (Disk_store.stats store).committed_lsn in

      (* T2: incident + retracted claim + superseded adr-014 rev=2 *)
      let l_inc, r_inc = append store ~id:"inc-1" ~valid_from:1000L ~entity_type:"incident" ~key:"inc-404"
          ~refs:[ ref_to "impacts" "service" "checkout-api" ]
          "{\"severity\":\"sev1\",\"summary\":\"Checkout latency spike and handshake resets\"}" in
      let l_clm, r_clm = append store ~id:"clm-1" ~valid_from:1000L ~entity_type:"claim" ~key:"clm-false"
          "{\"status\":\"open\",\"summary\":\"Suspected certificate stall\"}" in
      let l_adr2, r_adr2 = append store ~id:"d-2" ~valid_from:2000L ~entity_type:"decision" ~key:"adr-014"
          "{\"status\":\"superseded\",\"summary\":\"Auth token rotation mandate\"}" in
      let t2_lsn = (Disk_store.stats store).committed_lsn in

      (* T3: retract clm-false *)
      ignore (append store ~id:"ret-1" ~valid_from:1000L ~entity_type:"claim" ~key:"clm-false" ~kind:(Frame.Retract l_clm) "");
      let t3_lsn = (Disk_store.stats store).committed_lsn in

      (* Upsert derived vectors via POST /v1/vectors (256-dim -> 32 bytes binary!) *)
      let entry et key rev lsn field vec =
        JObject [ ("entity_type", JString et); ("key", JString key); ("rev", JInt rev); ("lsn", JInt lsn);
                  ("field", JString field); ("vector", jvec vec) ]
      in
      let up_body =
        json_to_string
          (JObject
             [
               ("model_id", JString "matryoshka-256"); ("dims", JInt 256L); ("indexed_up_to_lsn", JInt t3_lsn);
               ("entries", JArray [
                   entry "package" "tls-core" r_tls l_tls "summary" v_tls;
                   entry "package" "redis-pool" r_cache l_cache "summary" v_cache;
                   entry "package" "invoice-lib" r_bill l_bill "summary" v_billing;
                   entry "service" "checkout-api" r_hub l_hub "summary" (mix_vec v_tls 0.5 v_billing 0.5);
                   entry "decision" "adr-014" r_adr1 l_adr1 "summary" v_cache;
                   entry "decision" "adr-014" r_adr2 l_adr2 "summary" v_auth;
                   entry "incident" "inc-404" r_inc l_inc "summary" (mix_vec v_tls 0.9 v_auth 0.1);
                   entry "claim" "clm-false" r_clm l_clm "summary" v_tls;
                 ]);
             ])
      in
      let st, up_j = http store vectors "POST" "/v1/vectors" ~body:up_body in
      check (st = 200 && jint "indexed" up_j = 8 && jint "binary_bytes_per_vec" up_j = 32)
        "POST /v1/vectors indexes 8 entries at 32 binary bytes/vector";

      (* 1. GET /v1/vectors & GET /v1/catalog expose vector_spaces *)
      let st_l, list_j = http store vectors "GET" "/v1/vectors" in
      check (st_l = 200 && List.length (jarr "spaces" list_j) = 1) "GET /v1/vectors lists space";
      let st_c, cat_j = http store vectors "GET" "/v1/catalog" in
      check (st_c = 200 && List.length (jarr "vector_spaces" cat_j) = 1) "GET /v1/catalog exposes vector_spaces";

      (* 2. Strict model_id and dims isolation *)
      let st_bad_m, _ = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [ ("model_id", JString "wrong-model"); ("vector", jvec v_tls) ])) in
      check (st_bad_m = 400) "unknown model_id rejected with 400";
      let st_bad_d, _ = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [ ("model_id", JString "matryoshka-256"); ("vector", jvec [| 1.0; 2.0 |]) ])) in
      check (st_bad_d = 400) "mismatched vector dims rejected with 400";

      (* 3. Pure vector search at T3: retracted clm-false MUST NOT leak, tls-core/inc-404 rank top *)
      let st_v, v_j = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [
              ("model_id", JString "matryoshka-256"); ("vector", jvec v_tls);
              ("known_at", JInt t3_lsn); ("valid_at", JInt 2500L); ("k", JInt 5L) ])) in
      check (st_v = 200 && jstr "mode" v_j = "vector" && jint "unindexed_tail_count" v_j = 0) "T3 vector search 200";
      let keys_t3 = List.map (jstr "key") (jarr "matches" v_j) in
      check (not (List.mem "clm-false" keys_t3)) "retracted clm-false must never appear in T3 vector hits";
      check (List.hd keys_t3 = "tls-core") "exact cosine match tls-core ranks #1";
      check (jfloat "score" (List.hd (jarr "matches" v_j)) > 0.95) "int8 rescore accuracy > 0.95";

      (* 4. Bitemporal cutoff at T1: T2 incident inc-404 MUST NOT leak; rev=1 vs rev=2 of adr-014 *)
      let _, v_t1 = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [
              ("model_id", JString "matryoshka-256"); ("vector", jvec v_tls);
              ("known_at", JInt t1_lsn); ("valid_at", JInt 1500L); ("k", JInt 5L) ])) in
      check (not (List.mem "inc-404" (List.map (jstr "key") (jarr "matches" v_t1)))) "T1 cutoff hides T2 incident";
      let _, v_auth_early = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [
              ("model_id", JString "matryoshka-256"); ("vector", jvec v_auth); ("entity_type", JString "decision");
              ("known_at", JInt t2_lsn); ("valid_at", JInt 1500L); ("k", JInt 1L) ])) in
      let _, v_auth_late = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [
              ("model_id", JString "matryoshka-256"); ("vector", jvec v_auth); ("entity_type", JString "decision");
              ("known_at", JInt t2_lsn); ("valid_at", JInt 2500L); ("k", JInt 1L) ])) in
      check (jfloat "score" (List.hd (jarr "matches" v_auth_late)) > 0.95
             && jfloat "score" (List.hd (jarr "matches" v_auth_early)) < 0.2)
        "bitemporal revision isolation: adr-014 matches v_auth only at valid_at=2500 (rev=2), not valid_at=1500 (rev=1)";

      (* 5. Pre-filtered field=value + hybrid RRF (q + vector) + honest unindexed_tail_count *)
      ignore (append store ~id:"tail-1" ~valid_from:1000L ~entity_type:"incident" ~key:"inc-unindexed"
                "{\"severity\":\"sev1\",\"summary\":\"Fresh unindexed outage\"}");
      let _, hyb_j = http store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [
              ("model_id", JString "matryoshka-256"); ("vector", jvec v_tls); ("q", JString "unindexed");
              ("field", JString "severity"); ("value", JString "sev1"); ("k", JInt 5L) ])) in
      check (jstr "mode" hyb_j = "hybrid_rrf" && jint "unindexed_tail_count" hyb_j = 1)
        "hybrid_rrf reports honest unindexed_tail_count=1 and fuses unindexed keyword tail with vector hits";
      let hyb_keys = List.map (jstr "key") (jarr "matches" hyb_j) in
      check (List.mem "inc-404" hyb_keys && List.mem "inc-unindexed" hyb_keys) "hybrid RRF returns both vector and tail keyword hit";

      (* 6. Hub-routing cue: POST /v1/graph/expand ranks checkout-api neighbors by likeness to v_billing *)
      let st_exp, exp_j = http store vectors "POST" "/v1/graph/expand"
          ~body:(json_to_string (JObject [
              ("type", JString "service"); ("key", JString "checkout-api"); ("direction", JString "out");
              ("depth", JInt 1L); ("model_id", JString "matryoshka-256"); ("vector", jvec v_billing) ])) in
      check (st_exp = 200) "POST /v1/graph/expand 200";
      let ranked_keys = List.map (jstr "key") (jarr "nodes" exp_j) in
      check (List.hd ranked_keys = "invoice-lib") "hub-routing vector ranks invoice-lib first among checkout-api neighbors";

      (* 6b. Compact binary framing round-trip, torn-tail, legacy hex compat & size ratio *)
      test_binary_sidecar dir store vpath vectors v_tls v_cache v_billing v_auth
        (l_tls, r_tls) (l_cache, r_cache) t3_lsn;

      (* 7. Sidecar crash recovery, empty space persistence, negative rev/lsn guard & huge k *)
      let st_neg, _ = http store vectors "POST" "/v1/vectors"
          ~body:(json_to_string (JObject [ ("model_id", JString "matryoshka-256"); ("dims", JInt 256L);
            ("entries", JArray [ entry "package" "tls-core" (-1L) 1L "summary" v_tls ]) ])) in
      check (st_neg = 400) "negative rev rejected with 400";
      let st_es, _ = http store vectors "POST" "/v1/vectors"
          ~body:(json_to_string (JObject [ ("model_id", JString "empty-space"); ("dims", JInt 8L);
            ("indexed_up_to_lsn", JInt 0L); ("entries", JArray []) ])) in
      check (st_es = 200) "empty space registration succeeds";
      let oc = open_out_gen [ Open_append; Open_binary ] 0o644 vpath in
      output_string oc "deadbeef\tV\tcorrupt_torn_tail_without_valid_crc\n";
      close_out oc;
      let reloaded = Vector_index.create ~path:vpath () in
      check (List.exists (fun (s : Vector_index.space_stats) -> s.model_id = "empty-space") (Vector_index.spaces reloaded))
        "empty space persists across restart";
      let st_r, r_j = http store reloaded "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [ ("model_id", JString "matryoshka-256"); ("vector", jvec v_cache); ("k", JInt 4611686018427387900L) ])) in
      check (st_r = 200 && jstr "key" (List.hd (jarr "matches" r_j)) = "redis-pool")
        "sidecar replay skips corrupt torn tail, preserves vectors, and clamps huge k";

      (* 8. UF grants auth on /v1/vectors, /v1/index/search, /v1/graph/expand *)
      let secret = "0123456789abcdef0123456789abcdef" in
      let auth = ok (Grant_auth.hs256_config ~secret ()) in
      let tok scopes = ok (Grant_jwt.sign_hs256 ~secret ~issuer:"uf-local" ~audience:"recollect" ~subject:"bot" ~scopes ~ttl_s:300 ()) in
      let hdr t = [ ("Authorization", "Bearer " ^ t) ] in
      let s1, _ = http ~auth store vectors "POST" "/v1/vectors" ~body:up_body in
      let s2, _ = http ~auth ~headers:(hdr (tok [ "recollect:read" ])) store vectors "POST" "/v1/vectors" ~body:up_body in
      let s3, _ = http ~auth ~headers:(hdr (tok [ "recollect:write" ])) store vectors "POST" "/v1/vectors" ~body:up_body in
      let s4, _ = http ~auth ~headers:(hdr (tok [ "recollect:write" ])) store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [ ("q", JString "checkout") ])) in
      let s5, _ = http ~auth ~headers:(hdr (tok [ "recollect:read" ])) store vectors "POST" "/v1/index/search"
          ~body:(json_to_string (JObject [ ("q", JString "checkout") ])) in
      check (s1 = 401 && s2 = 403 && s3 = 200 && s4 = 403 && s5 = 200)
        "grants enforce recollect:write on POST /v1/vectors and recollect:read on POST /v1/index/search")

let () =
  with_temp_dir run_suite;
  print_endline "PASS: vector predicates v0 (RaBitQ binary+int8, bitemporal/retraction isolation, RRF hybrid, hub routing, torn-tail recovery, grants)"
