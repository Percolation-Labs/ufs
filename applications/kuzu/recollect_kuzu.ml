(* CLI connecting to live recollectd (GET /v1/reconstruct) and exporting a
   reviewable, ready-to-load KuzuDB temporal graph bundle. *)

open Recollect
open Http_json
open Recollect_kuzu_lib

let ( let* ) = Result.bind

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jint k j = match jfield k j with Some (JInt n) -> Some n | _ -> None
let jlist k j = match jfield k j with Some (JArray xs) -> Some xs | _ -> None

let env_token () =
  let get k = match Sys.getenv_opt k with Some v when String.trim v <> "" -> Some v | _ -> None in
  match get "RECOLLECT_TOKEN" with
  | Some _ as t -> t
  | None -> ( match get "UF_RECOLLECT_TOKEN" with Some _ as t -> t | None -> get "UF_TOKEN" )

let parse_url raw =
  let s =
    if String.starts_with ~prefix:"http://" raw then String.sub raw 7 (String.length raw - 7)
    else raw
  in
  let s = match String.index_opt s '/' with Some i -> String.sub s 0 i | None -> s in
  match String.rindex_opt s ':' with
  | Some i -> (String.sub s 0 i, int_of_string (String.sub s (i + 1) (String.length s - i - 1)))
  | None -> (s, 7420)

let http_get ?token ~url ~path () =
  let host, port = parse_url url in
  let addrs = Unix.getaddrinfo host (string_of_int port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] in
  match addrs with
  | [] -> Error ("cannot resolve " ^ host)
  | ai :: _ ->
      let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () ->
          Unix.setsockopt fd Unix.TCP_NODELAY true;
          Unix.setsockopt_float fd Unix.SO_RCVTIMEO 15.0;
          Unix.connect fd ai.ai_addr;
          let auth = match token with Some t -> "Authorization: Bearer " ^ t ^ "\r\n" | None -> "" in
          let req =
            Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s:%d\r\n%sConnection: close\r\n\r\n"
              path host port auth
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
              let body = String.sub raw (sep + 4) (String.length raw - sep - 4) in
              match String.split_on_char ' ' first with
              | _ :: "200" :: _ -> Ok body
              | _ :: code :: _ -> Error (Printf.sprintf "HTTP %s: %s" code body)
              | _ -> Error "bad HTTP status line"))

let decode_ref ~default_stream j =
  match (jstr "edge_kind" j, jstr "target_type" j, jstr "target_key" j) with
  | Some edge_kind, Some target_type, Some target_key ->
      Some
        {
          Frame.edge_kind;
          target_stream = Option.value (jstr "target_stream" j) ~default:default_stream;
          target_type;
          target_key;
          target_rev = jint "target_rev" j;
        }
  | _ -> None

let decode_row ~default_stream j : Reconstruct.rel_row option =
  match (jstr "entity_type" j, jstr "key" j) with
  | Some entity_type, Some key ->
      let kind =
        match jstr "kind" j with
        | Some "tombstone" -> Frame.Tombstone
        | Some "omitted" -> Frame.Omitted { size = 0; digest_hex = ""; reason = "omitted" }
        | _ -> Frame.Live
      in
      let refs =
        Option.value (jlist "refs" j) ~default:[] |> List.filter_map (decode_ref ~default_stream)
      in
      Some
        {
          Reconstruct.stream = Option.value (jstr "stream" j) ~default:default_stream;
          entity_type;
          key;
          epoch = Option.value (jint "epoch" j) ~default:1L;
          rev = Option.value (jint "rev" j) ~default:1L;
          lsn = Option.value (jint "lsn" j) ~default:0L;
          valid_from_ms = Option.value (jint "valid_from_ms" j) ~default:0L;
          valid_to_ms = jint "valid_to_ms" j;
          kind;
          schema = Option.value (jstr "schema" j) ~default:"";
          author = Option.value (jstr "author" j) ~default:"";
          basis = [];
          payload = Option.value (jstr "payload" j) ~default:"";
          refs;
        }
  | _ -> None

let decode_obs ~default_stream j : Reconstruct.ref_observation option =
  match
    (jstr "source_type" j, jstr "source_key" j, jstr "edge_kind" j,
     jstr "target_type" j, jstr "target_key" j, jstr "status" j)
  with
  | Some source_type, Some source_key, Some edge_kind, Some target_type, Some target_key, Some st ->
      let status =
        match st with
        | "changed" ->
            Reconstruct.Changed
              {
                cited_rev = Option.value (jint "cited_rev" j) ~default:0L;
                current_rev = Option.value (jint "current_rev" j) ~default:0L;
              }
        | "retracted" ->
            Reconstruct.Retracted { cited_lsn = Option.value (jint "cited_lsn" j) ~default:0L }
        | "outside_coverage" -> Reconstruct.Outside_coverage
        | _ -> Reconstruct.Unavailable
      in
      Some
        {
          Reconstruct.source_stream = Option.value (jstr "source_stream" j) ~default:default_stream;
          source_type;
          source_key;
          source_rev = Option.value (jint "source_rev" j) ~default:0L;
          edge_kind;
          target_stream = Option.value (jstr "target_stream" j) ~default:default_stream;
          target_type;
          target_key;
          status;
        }
  | _ -> None

let decode_snapshot raw : (Reconstruct.snapshot, string) result =
  let* j = Json_parser.parse raw in
  let stream = Option.value (jstr "stream" j) ~default:"default" in
  let rows = Option.value (jlist "rows" j) ~default:[] |> List.filter_map (decode_row ~default_stream:stream) in
  let ref_observations =
    Option.value (jlist "ref_observations" j) ~default:[] |> List.filter_map (decode_obs ~default_stream:stream)
  in
  Ok
    {
      Reconstruct.lineage = Option.value (jstr "lineage" j) ~default:"";
      stream;
      known_at = Option.value (jint "known_at" j) ~default:0L;
      valid_at = Option.value (jint "valid_at" j) ~default:0L;
      projector_version = Option.value (jstr "projector_version" j) ~default:"";
      rows;
      edges = [];
      ref_observations;
      segments_scanned = 0;
      segments_pruned = 0;
      canonical_hash = Option.value (jstr "canonical_hash" j) ~default:"";
    }

let usage () =
  Printf.eprintf
    "Usage: recollect_kuzu --url http://127.0.0.1:7420 --out-dir <dir>\n\
    \                      [--known-at LSN] [--valid-at MS] [--policy reappear|suppress] [--token TOK]\n%!";
  exit 2

let () =
  let url =
    ref
      (match Sys.getenv_opt "UF_RECOLLECT_URL" with
      | Some u when String.trim u <> "" -> u
      | _ -> "http://127.0.0.1:7420")
  in
  let out_dir = ref "" in
  let known_at = ref None and valid_at = ref None and policy = ref "reappear" in
  let token = ref (env_token ()) in
  let rec parse = function
    | [] -> ()
    | ("--help" | "-h") :: _ -> usage ()
    | "--url" :: u :: rest -> url := u; parse rest
    | "--out-dir" :: d :: rest -> out_dir := d; parse rest
    | "--known-at" :: n :: rest -> known_at := Some (Int64.of_string n); parse rest
    | "--valid-at" :: n :: rest -> valid_at := Some (Int64.of_string n); parse rest
    | "--policy" :: p :: rest -> policy := p; parse rest
    | "--token" :: t :: rest -> token := Some t; parse rest
    | bad :: _ -> Printf.eprintf "unknown arg: %s\n%!" bad; usage ()
  in
  parse (List.tl (Array.to_list Sys.argv));
  if !out_dir = "" then (Printf.eprintf "recollect_kuzu: --out-dir is required\n%!"; usage ());
  let qs =
    List.filter_map Fun.id
      [
        Option.map (Printf.sprintf "known_at=%Ld") !known_at;
        Option.map (Printf.sprintf "valid_at=%Ld") !valid_at;
        Some ("policy=" ^ !policy);
      ]
  in
  let path = "/v1/reconstruct?" ^ String.concat "&" qs in
  let res =
    let* raw = http_get ?token:!token ~url:!url ~path () in
    let* snap = decode_snapshot raw in
    Kuzu_projector.export_snapshot ~out_dir:!out_dir snap
  in
  match res with
  | Error msg -> Printf.eprintf "recollect_kuzu: error: %s\n%!" msg; exit 1
  | Ok s ->
      Printf.printf
        "recollect_kuzu: ok out_dir=%s lineage=%s known_at=%Ld valid_at=%Ld nodes=%d edges=%d observations=%d hash=%s\n\
         cypher: %s\n%!"
        s.out_dir s.lineage s.known_at s.valid_at s.node_count s.edge_count s.observation_count
        (String.sub s.canonical_hash 0 (min 16 (String.length s.canonical_hash)))
        s.cypher_path
