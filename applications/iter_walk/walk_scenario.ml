(* HTTP client helpers + Zero-Projection Change-Control & Incident Governance
   scenario seeder for iterated agent graph walking. *)

open Recollect
open Http_json

type landmarks = {
  t1_release_lsn : int64;
  t2_crisis_lsn : int64;
  t3_retracted_lsn : int64;
}

let parse_url raw =
  let s =
    if String.starts_with ~prefix:"http://" raw then String.sub raw 7 (String.length raw - 7)
    else raw
  in
  let s = match String.index_opt s '/' with Some i -> String.sub s 0 i | None -> s in
  match String.rindex_opt s ':' with
  | Some i -> (String.sub s 0 i, int_of_string (String.sub s (i + 1) (String.length s - i - 1)))
  | None -> (s, 7420)

let url_encode s =
  let buf = Buffer.create (String.length s + 16) in
  String.iter
    (fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char buf c
      | ' ' -> Buffer.add_string buf "%20"
      | _ -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buf

let http_req ?token ~meth ~url ~path ?(body = "") () =
  let host, port = parse_url url in
  let addrs = Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] in
  match addrs with
  | [] -> Error ("cannot resolve " ^ host)
  | ai :: _ ->
      try
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
          (fun () ->
            Unix.setsockopt fd Unix.TCP_NODELAY true;
            Unix.setsockopt_float fd Unix.SO_RCVTIMEO 15.0;
            Unix.connect fd ai.ai_addr;
            let auth = match token with Some t -> "Authorization: Bearer " ^ t ^ "\r\n" | None -> "" in
            let content_hdr =
              if body = "" then ""
              else Printf.sprintf "Content-Type: application/json\r\nContent-Length: %d\r\n" (String.length body)
            in
            let req =
              Printf.sprintf "%s %s HTTP/1.1\r\nHost: %s:%d\r\n%s%sConnection: close\r\n\r\n%s"
                meth path host port auth content_hdr body
            in
            let rec send off =
              if off < String.length req then
                let n = Unix.write_substring fd req off (String.length req - off) in
                send (off + n)
            in
            send 0;
            let buf = Buffer.create 4096 and tmp = Bytes.create 8192 in
            let rec recv () =
              match Unix.read fd tmp 0 8192 with
              | 0 -> ()
              | n -> Buffer.add_subbytes buf tmp 0 n; recv ()
              | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
            in
            recv ();
            let raw = Buffer.contents buf in
            let rec find i =
              if i + 3 >= String.length raw then None
              else if String.sub raw i 4 = "\r\n\r\n" then Some i
              else find (i + 1)
            in
            match find 0 with
            | None -> Error "malformed HTTP response"
            | Some sep -> (
                let first = List.hd (String.split_on_char '\r' (String.sub raw 0 sep)) in
                let resp_body = String.sub raw (sep + 4) (String.length raw - sep - 4) in
                match String.split_on_char ' ' first with
                | _ :: code :: _ -> Ok (int_of_string code, resp_body)
                | _ -> Error "bad HTTP status line"))
      with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s: %s" fn (Unix.error_message e))

let get_json ?token ~url ~path () =
  match http_req ?token ~meth:"GET" ~url ~path () with
  | Error e -> Error e
  | Ok (code, body) -> (
      match Json_parser.parse body with
      | Ok j -> Ok (code, j)
      | Error e -> Error (Printf.sprintf "HTTP %d JSON parse error: %s" code e))

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jint k j = match jfield k j with Some (JInt n) -> Some n | _ -> None

let post_frame ?token ~url ~id ~valid_from ?valid_to ~entity_type ~key ?(kind = "live") ?retract_lsn
    ?(author = "platform-bot") ?(refs = []) payload =
  let ref_j (edge_kind, target_type, target_key, rev_opt) =
    let base =
      [
        ("edge_kind", JString edge_kind);
        ("target_type", JString target_type);
        ("target_key", JString target_key);
      ]
    in
    JObject (match rev_opt with None -> base | Some r -> base @ [ ("target_rev", JInt r) ])
  in
  let fields =
    [
      ("request_id", JString id);
      ("commit_ts_ms", JInt valid_from);
      ("valid_from_ms", JInt valid_from);
      ("entity_type", JString entity_type);
      ("key", JString key);
      ("kind", JString kind);
      ("schema", JString (entity_type ^ ".v1"));
      ("author", JString author);
      ("payload", JString payload);
      ("refs", JArray (List.map ref_j refs));
    ]
    @ (match valid_to with None -> [] | Some v -> [ ("valid_to_ms", JInt v) ])
    @ (match retract_lsn with None -> [] | Some l -> [ ("retract_lsn", JInt l) ])
  in
  let body = json_to_string (JObject fields) in
  match http_req ?token ~meth:"POST" ~url ~path:"/v1/append" ~body () with
  | Ok ((200 | 201), resp) -> (
      match Json_parser.parse resp with
      | Ok j -> (match jint "lsn" j with Some lsn -> lsn | None -> failwith ("no lsn in " ^ resp))
      | Error e -> failwith ("append parse error: " ^ e))
  | Ok (code, resp) -> failwith (Printf.sprintf "append %s failed HTTP %d: %s" id code resp)
  | Error e -> failwith ("append transport error: " ^ e)

let seed ?token ~url () : landmarks =
  let p = post_frame ?token ~url in
  (* T1: Friday release topology, approved objective & temporary crypto waiver *)
  ignore (p ~id:"w-obj-1" ~valid_from:1000L ~entity_type:"objective" ~key:"obj-checkout-slo"
            ~author:"vp-eng"
            "{\"status\":\"approved\",\"slo_ms\":120,\"summary\":\"Checkout p99 under 120ms with zero unmitigated critical crypto exposure\"}");
  ignore (p ~id:"w-pkg-tls" ~valid_from:1000L ~entity_type:"package" ~key:"tls-core"
            "{\"version\":\"1.8.2\",\"tier\":\"crypto\",\"summary\":\"Core TLS handshake library\"}");
  ignore (p ~id:"w-pkg-mux" ~valid_from:1000L ~entity_type:"package" ~key:"http-mux"
            ~refs:[ ("depends_on", "package", "tls-core", Some 1L) ]
            "{\"version\":\"3.4.0\",\"tier\":\"network\",\"summary\":\"HTTP/2 multiplexer\"}");
  ignore (p ~id:"w-pkg-cache" ~valid_from:1000L ~entity_type:"package" ~key:"redis-pool"
            "{\"version\":\"2.1.0\",\"tier\":\"cache\",\"summary\":\"Redis connection pool\"}");
  ignore (p ~id:"w-svc-checkout" ~valid_from:1000L ~entity_type:"service" ~key:"checkout-api"
            ~refs:[ ("depends_on", "package", "http-mux", None); ("depends_on", "package", "redis-pool", None) ]
            "{\"env\":\"prod\",\"tier\":\"tier0\",\"rps\":18500,\"summary\":\"Primary checkout API\"}");
  ignore (p ~id:"w-svc-edge" ~valid_from:1000L ~entity_type:"service" ~key:"edge-gateway"
            ~refs:[ ("calls", "service", "checkout-api", None) ]
            "{\"env\":\"prod\",\"tier\":\"tier0\",\"rps\":42000,\"summary\":\"Public ingress gateway\"}");
  ignore (p ~id:"w-svc-billing" ~valid_from:1000L ~entity_type:"service" ~key:"billing-api"
            "{\"env\":\"prod\",\"tier\":\"tier1\",\"rps\":4200,\"summary\":\"Invoice settlement service\"}");
  ignore (p ~id:"w-svc-analytics" ~valid_from:1000L ~entity_type:"service" ~key:"analytics-etl"
            "{\"env\":\"staging\",\"tier\":\"tier2\",\"rps\":120,\"summary\":\"Nightly warehouse loader\"}");
  ignore (p ~id:"w-adr-009" ~valid_from:1000L ~entity_type:"decision" ~key:"adr-009" ~author:"sre-lead"
            ~refs:[ ("applies_to", "package", "redis-pool", None) ]
            "{\"status\":\"approved\",\"summary\":\"Keep checkout cache TTL at 300s\"}");
  let t1_release_lsn =
    p ~id:"w-adr-014" ~valid_from:1000L ~entity_type:"decision" ~key:"adr-014" ~author:"sec-arch"
      ~refs:[ ("applies_to", "package", "tls-core", Some 1L); ("authorized_by", "objective", "obj-checkout-slo", None) ]
      "{\"status\":\"approved\",\"summary\":\"Temporary waiver allowing tls-core 1.8.2 until Q4 freeze\"}"
  in

  (* T2: Monday SEV1 incident, red-herring cache claim, backdated critical CVE, superseding ADR *)
  let false_claim_lsn =
    p ~id:"w-clm-cache" ~valid_from:1000L ~entity_type:"claim" ~key:"clm-cache-regression"
      ~author:"oncall-bot"
      ~refs:[ ("blames", "decision", "adr-009", None); ("blames", "package", "redis-pool", None) ]
      "{\"status\":\"open\",\"confidence\":70,\"summary\":\"Checkout latency caused by redis-pool cache eviction\"}"
  in
  ignore (p ~id:"w-inc-404" ~valid_from:1000L ~entity_type:"incident" ~key:"inc-404" ~author:"pagerduty"
            ~refs:[ ("impacts", "service", "checkout-api", None); ("cites", "claim", "clm-cache-regression", Some 1L) ]
            "{\"status\":\"open\",\"severity\":\"sev1\",\"summary\":\"Checkout latency spike and TLS handshake resets\"}");
  ignore (p ~id:"w-cve-4109" ~valid_from:1000L ~entity_type:"advisory" ~key:"cve-2026-4109" ~author:"sec-feed"
            ~refs:[ ("affects", "package", "tls-core", Some 1L) ]
            "{\"severity\":\"critical\",\"cvss\":98,\"summary\":\"Remote DoS and handshake stall in tls-core 1.8.2\"}");
  ignore (p ~id:"w-ev-pcap" ~valid_from:1000L ~entity_type:"evidence" ~key:"ev-pcap-88" ~author:"net-sre"
            ~refs:[ ("supports", "incident", "inc-404", None); ("pinpoints", "package", "tls-core", None) ]
            "{\"capture\":\"pcap-88\",\"summary\":\"Packet capture shows handshake stalls inside tls-core\"}");
  ignore (p ~id:"w-adr-014-v2" ~valid_from:2000L ~entity_type:"decision" ~key:"adr-014" ~author:"sec-arch"
            ~refs:[ ("applies_to", "package", "tls-core", Some 1L) ]
            "{\"status\":\"superseded\",\"summary\":\"Waiver revoked due to cve-2026-4109\"}");
  let t2_crisis_lsn =
    p ~id:"w-adr-021" ~valid_from:2000L ~entity_type:"decision" ~key:"adr-021" ~author:"ciso"
      ~refs:
        [
          ("supersedes", "decision", "adr-014", None);
          ("mitigates", "advisory", "cve-2026-4109", None);
          ("authorized_by", "objective", "obj-checkout-slo", None);
        ]
      "{\"status\":\"approved\",\"summary\":\"Revoke tls-core 1.8.2 waiver and force emergency upgrade to 1.8.3\"}"
  in

  (* T3: Tuesday forensics retracts the false cache-eviction hypothesis *)
  let t3_retracted_lsn =
    p ~id:"w-retract-cache" ~valid_from:1000L ~entity_type:"claim" ~key:"clm-cache-regression"
      ~kind:"retract" ~retract_lsn:false_claim_lsn ~author:"sre-lead" ""
  in
  { t1_release_lsn; t2_crisis_lsn; t3_retracted_lsn }
