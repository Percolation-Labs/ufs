(* Rich Cloud Production Platform & Incident Forensics dataset seeder.
   Seeds 6 entity types (team, package, service, advisory, incident, claim) and
   7 relationship kinds (owned_by, depends_on, calls, affects, impacts,
   attributed_to, cites) across 3 bitemporal landmarks:
     T1 (Friday release)   — clean prod release, SOC2 sign-off active
     T2 (Monday crisis)    — retroactive zero-day CVE (backdated to Friday),
                             bounded JWT CVE, emergency patches causing pin drift
     T3 (Tuesday forensics)— false-positive CVE retracted, incident resolved *)

open Recollect
open Http_json

let parse_url raw =
  let s =
    if String.starts_with ~prefix:"http://" raw then String.sub raw 7 (String.length raw - 7)
    else raw
  in
  let s = match String.index_opt s '/' with Some i -> String.sub s 0 i | None -> s in
  match String.rindex_opt s ':' with
  | Some i -> (String.sub s 0 i, int_of_string (String.sub s (i + 1) (String.length s - i - 1)))
  | None -> (s, 7420)

let post_append ~url ?token body =
  let host, port = parse_url url in
  let ai = List.hd (Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]) in
  let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
  Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.connect fd ai.ai_addr;
    let auth = match token with Some t -> "Authorization: Bearer " ^ t ^ "\r\n" | None -> "" in
    let req =
      Printf.sprintf
        "POST /v1/append HTTP/1.1\r\nHost: %s:%d\r\n%sContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
        host port auth (String.length body) body
    in
    ignore (Unix.write_substring fd req 0 (String.length req));
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec recv () =
      match Unix.read fd tmp 0 4096 with 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; recv ()
    in
    recv ();
    let raw = Buffer.contents buf in
    let rec sep i = if String.sub raw i 4 = "\r\n\r\n" then i else sep (i + 1) in
    let i = sep 0 in
    let resp = String.sub raw (i + 4) (String.length raw - i - 4) in
    match Json_parser.parse resp with
    | Ok (JObject fs) -> (match List.assoc_opt "lsn" fs with Some (JInt l) -> l | _ -> failwith ("no lsn: " ^ resp))
    | _ -> failwith ("bad append response: " ^ resp))

let r ?rev ek tt tk =
  let b = [ ("edge_kind", JString ek); ("target_type", JString tt); ("target_key", JString tk) ] in
  JObject (match rev with Some v -> b @ [ ("target_rev", JInt v) ] | None -> b)

let emit ~url ?token ~rid ~et ~key ~vf ?vt ?(kind = "live") ?retract_lsn ?(refs = []) payload =
  let fs =
    [ ("request_id", JString rid); ("schema", JString "forensics.graph:v1@1"); ("author", JString "forensics-seed:v1");
      ("entity_type", JString et); ("key", JString key); ("valid_from_ms", JInt vf);
      ("kind", JString kind); ("payload", JString payload); ("refs", JArray refs) ]
  in
  let fs = match vt with Some v -> fs @ [ ("valid_to_ms", JInt v) ] | None -> fs in
  let fs = match retract_lsn with Some l -> fs @ [ ("retract_lsn", JInt l) ] | None -> fs in
  post_append ~url ?token (json_to_string (JObject fs))

let seed ~url ?token () =
  let send = emit ~url ?token in
  (* 1. Teams *)
  List.iter
    (fun (k, oncall, tier) ->
      ignore (send ~rid:("t-" ^ k) ~et:"team" ~key:k ~vf:1000L
        (Printf.sprintf {|{"oncall":"%s","tier":"%s"}|} oncall tier)))
    [ ("team-payments", "priya@corp", "tier0");
      ("team-identity", "marcus@corp", "tier0");
      ("team-platform", "elena@corp", "tier1");
      ("team-ml", "kenji@corp", "tier1");
      ("team-security", "saoirse@corp", "tier0") ];

  (* 2. Deep transitive package DAG (4 hops deep) *)
  let pkg k ver refs =
    ignore (send ~rid:("p1-" ^ k) ~et:"package" ~key:k ~vf:1000L ~refs
      (Printf.sprintf {|{"version":"%s","ecosystem":"native"}|} ver))
  in
  pkg "pkg-openssl-ffi" "3.1.0" [];
  pkg "pkg-crypto-kdf" "1.4.2" [ r ~rev:1L "depends_on" "package" "pkg-openssl-ffi" ];
  pkg "pkg-http2-core" "2.8.0" [ r ~rev:1L "depends_on" "package" "pkg-openssl-ffi" ];
  pkg "pkg-jwt-verify" "4.0.1" [ r ~rev:1L "depends_on" "package" "pkg-crypto-kdf" ];
  pkg "pkg-grpc-codec" "1.9.0" [ r ~rev:1L "depends_on" "package" "pkg-http2-core" ];
  pkg "pkg-raft-client" "0.7.0" [ r ~rev:1L "depends_on" "package" "pkg-grpc-codec" ];
  pkg "pkg-sql-driver" "5.2.0" [ r ~rev:1L "depends_on" "package" "pkg-openssl-ffi" ];
  pkg "pkg-otel-sdk" "1.12.0" [ r ~rev:1L "depends_on" "package" "pkg-http2-core" ];
  pkg "pkg-yaml-loader" "2.3.1" [];
  pkg "pkg-json-fast" "3.4.0" [];

  (* 3. Production & staging services with owned_by, depends_on (pinned revs), and runtime RPC calls *)
  let svc k team env tier rps refs =
    send ~rid:("s1-" ^ k) ~et:"service" ~key:k ~vf:1000L
      ~refs:(r "owned_by" "team" team :: refs)
      (Printf.sprintf {|{"env":"%s","tier":"%s","rps":%d}|} env tier rps)
  in
  ignore (svc "svc-ledger" "team-payments" "prod" "tier0" 4200
    [ r ~rev:1L "depends_on" "package" "pkg-raft-client"; r ~rev:1L "depends_on" "package" "pkg-sql-driver" ]);
  ignore (svc "svc-session-vault" "team-identity" "prod" "tier0" 8900
    [ r ~rev:1L "depends_on" "package" "pkg-crypto-kdf"; r ~rev:1L "depends_on" "package" "pkg-sql-driver" ]);
  ignore (svc "svc-auth-broker" "team-identity" "prod" "tier0" 12400
    [ r ~rev:1L "depends_on" "package" "pkg-jwt-verify"; r "calls" "service" "svc-session-vault" ]);
  ignore (svc "svc-fraud-scorer" "team-ml" "prod" "tier1" 3100
    [ r ~rev:1L "depends_on" "package" "pkg-json-fast"; r ~rev:1L "depends_on" "package" "pkg-yaml-loader";
      r "calls" "service" "svc-ledger" ]);
  ignore (svc "svc-checkout" "team-payments" "prod" "tier0" 6500
    [ r ~rev:1L "depends_on" "package" "pkg-grpc-codec";
      r "calls" "service" "svc-auth-broker"; r "calls" "service" "svc-fraud-scorer"; r "calls" "service" "svc-ledger" ]);
  ignore (svc "svc-edge-gateway" "team-platform" "prod" "tier0" 24000
    [ r ~rev:1L "depends_on" "package" "pkg-http2-core";
      r "calls" "service" "svc-auth-broker"; r "calls" "service" "svc-checkout" ]);
  ignore (svc "svc-webhook-dispatcher" "team-platform" "prod" "tier1" 1800
    [ r ~rev:1L "depends_on" "package" "pkg-json-fast"; r "calls" "service" "svc-checkout" ]);
  ignore (svc "svc-billing-cron" "team-payments" "prod" "tier1" 400
    [ r ~rev:1L "depends_on" "package" "pkg-json-fast"; r "calls" "service" "svc-ledger" ]);
  ignore (svc "svc-model-router" "team-ml" "prod" "tier1" 2700
    [ r ~rev:1L "depends_on" "package" "pkg-otel-sdk"; r "calls" "service" "svc-fraud-scorer" ]);
  ignore (svc "svc-search-indexer" "team-platform" "staging" "tier2" 600
    [ r ~rev:1L "depends_on" "package" "pkg-yaml-loader"; r ~rev:1L "depends_on" "package" "pkg-json-fast" ]);
  ignore (svc "svc-audit-sink" "team-security" "prod" "tier0" 5100
    [ r ~rev:1L "depends_on" "package" "pkg-raft-client"; r ~rev:1L "depends_on" "package" "pkg-otel-sdk" ]);
  ignore (svc "svc-admin-console" "team-security" "prod" "tier1" 250
    [ r ~rev:1L "depends_on" "package" "pkg-json-fast"; r "calls" "service" "svc-auth-broker"; r "calls" "service" "svc-audit-sink" ]);

  (* 4. Pre-incident compliance sign-off pinning clean Friday release *)
  let t1_release =
    send ~rid:"c-soc2-q4" ~et:"claim" ~key:"signoff-soc2-q4" ~vf:1100L
      ~refs:[ r ~rev:1L "cites" "package" "pkg-openssl-ffi"; r ~rev:1L "cites" "package" "pkg-jwt-verify";
              r ~rev:1L "cites" "service" "svc-checkout" ]
      {|{"status":"approved","auditor":"sec-review"}|}
  in

  (* 5. Monday crisis: retroactive CVEs (backdated to valid_from=1200) + incidents + emergency upgrades *)
  ignore (send ~rid:"a-4109" ~et:"advisory" ~key:"cve-2026-4109" ~vf:1200L
    ~refs:[ r "affects" "package" "pkg-openssl-ffi" ]
    {|{"severity":"critical","cvss":98,"summary":"Remote memory disclosure in TLS handshake"}|});
  ignore (send ~rid:"a-4115" ~et:"advisory" ~key:"cve-2026-4115" ~vf:1200L ~vt:2200L
    ~refs:[ r "affects" "package" "pkg-jwt-verify" ]
    {|{"severity":"high","cvss":84,"summary":"JWT audience confusion under clock skew"}|});
  let fp_lsn =
    send ~rid:"a-4199" ~et:"advisory" ~key:"cve-2026-4199" ~vf:1200L
      ~refs:[ r "affects" "package" "pkg-yaml-loader" ]
      {|{"severity":"high","cvss":78,"summary":"Suspected YAML anchor DoS (scanner heuristic)"}|}
  in
  ignore (send ~rid:"a-4204" ~et:"advisory" ~key:"cve-2026-4204" ~vf:1250L
    ~refs:[ r "affects" "package" "pkg-http2-core" ]
    {|{"severity":"medium","cvss":61,"summary":"HTTP/2 rapid-reset stream starvation"}|});

  ignore (send ~rid:"i-2041" ~et:"incident" ~key:"inc-2041" ~vf:1350L
    ~refs:[ r "impacts" "service" "svc-checkout"; r "impacts" "service" "svc-edge-gateway";
            r "attributed_to" "advisory" "cve-2026-4109" ]
    {|{"sev":"sev1","status":"active","minutes":47}|});
  ignore (send ~rid:"i-2042" ~et:"incident" ~key:"inc-2042" ~vf:1400L
    ~refs:[ r "impacts" "service" "svc-auth-broker"; r "attributed_to" "advisory" "cve-2026-4115" ]
    {|{"sev":"sev2","status":"active","minutes":22}|});
  ignore (send ~rid:"i-2043" ~et:"incident" ~key:"inc-2043" ~vf:1420L
    ~refs:[ r "impacts" "service" "svc-fraud-scorer"; r "attributed_to" "advisory" "cve-2026-4199" ]
    {|{"sev":"sev2","status":"triaging","minutes":15}|});
  ignore (send ~rid:"c-triage-2043" ~et:"claim" ~key:"triage-2043" ~vf:1430L
    ~refs:[ r "cites" "advisory" "cve-2026-4199"; r "cites" "incident" "inc-2043" ]
    {|{"status":"escalated","auditor":"oncall-ml"}|});

  (* Emergency patches at valid_from=2200 -> rev 2 of pkg-openssl-ffi & pkg-jwt-verify *)
  ignore (send ~rid:"p2-openssl" ~et:"package" ~key:"pkg-openssl-ffi" ~vf:2200L
    {|{"version":"3.1.1-sec1","ecosystem":"native"}|});
  let t2_crisis =
    send ~rid:"p2-jwt" ~et:"package" ~key:"pkg-jwt-verify" ~vf:2200L
      ~refs:[ r ~rev:1L "depends_on" "package" "pkg-crypto-kdf" ]
      {|{"version":"4.0.2-sec1","ecosystem":"native"}|}
  in

  (* 6. Tuesday forensics: retract false-positive cve-2026-4199 *)
  let t3_retracted =
    send ~rid:"r-4199" ~et:"advisory" ~key:"cve-2026-4199" ~vf:1200L
      ~kind:"retract" ~retract_lsn:fp_lsn {|{"reason":"verified false positive"}|}
  in
  (t1_release, t2_crisis, t3_retracted)

let () =
  let url = ref "http://127.0.0.1:7420" in
  let token = ref (Sys.getenv_opt "RECOLLECT_TOKEN") in
  let rec parse = function
    | [] -> ()
    | "--url" :: u :: rest -> url := u; parse rest
    | "--token" :: t :: rest -> token := Some t; parse rest
    | bad :: _ -> Printf.eprintf "Usage: recollect_kuzu_seed [--url URL] [--token TOK] (bad: %s)\n%!" bad; exit 2
  in
  parse (List.tl (Array.to_list Sys.argv));
  let t1, t2, t3 = seed ~url:!url ?token:!token () in
  Printf.printf "T1_RELEASE_LSN=%Ld\nT2_CRISIS_LSN=%Ld\nT3_RETRACTED_LSN=%Ld\n%!" t1 t2 t3
