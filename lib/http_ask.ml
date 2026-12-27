(* HTTP handler for POST /v1/ask over a live Recollect store. *)

open Http_types
open Http_json
open Http_response

let ( let* ) = Result.bind

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr_opt k j = match jfield k j with Some (JString s) when String.trim s <> "" -> Some (String.trim s) | _ -> None
let jbool_opt k j = match jfield k j with Some (JBool b) -> Some b | _ -> None

let jint64_opt k j =
  match jfield k j with None | Some JNull -> Ok None | Some (JInt n) -> Ok (Some n) | _ -> Error ("field '" ^ k ^ "' must be int")

let jint_opt k j = Result.map (Option.map Int64.to_int) (jint64_opt k j)

let parse_float_array k j =
  match jfield k j with
  | None | Some JNull -> Ok None
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (Some (Array.of_list (List.rev acc)))
        | JFloat f :: rest -> loop (f :: acc) rest
        | JInt n :: rest -> loop (Int64.to_float n :: acc) rest
        | _ -> Error ("field '" ^ k ^ "' must be an array of numbers")
      in
      loop [] xs
  | _ -> Error ("field '" ^ k ^ "' must be an array of numbers")

(* Warm per-snapshot Semantic_ask.session cache so repeated POST /v1/ask calls skip BM25 rebuild. *)
let sess_mu = Mutex.create ()
let sess_cache : (string * int64 * int64 * string option * bool, Semantic_ask.session) Hashtbl.t = Hashtbl.create 8

let get_or_create_session ?cache ~use_vectors ?known_at ?valid_at ?entity_type ~vectors store =
  let st = Disk_store.stats store in
  let ka = Option.value known_at ~default:st.committed_lsn in
  let va = Option.value valid_at ~default:Int64.max_int in
  let ck = (st.lineage ^ ":" ^ st.segment_path, ka, va, entity_type, use_vectors) in
  Mutex.lock sess_mu;
  let hit = Hashtbl.find_opt sess_cache ck in
  Mutex.unlock sess_mu;
  match hit with
  | Some s -> s
  | None ->
      let s = Semantic_ask.create_session ?cache ~use_vectors ~known_at:ka ~valid_at:va ?entity_type ~vectors store in
      Mutex.lock sess_mu;
      if Hashtbl.length sess_cache >= 8 then Hashtbl.clear sess_cache;
      Hashtbl.replace sess_cache ck s;
      Mutex.unlock sess_mu;
      s

let handle_ask ?cache vectors store (req : request) =
  let parsed =
    let* body = Json_parser.parse req.body in
    let* () = match body with JObject _ -> Ok () | _ -> Error "request body must be a JSON object" in
    let* question = match jstr_opt "question" body with Some q -> Ok q | None -> Error "missing required 'question'" in
    let* known_at = jint64_opt "known_at" body in
    let* valid_at = jint64_opt "valid_at" body in
    let* max_hops = jint_opt "hops" body in
    let* () =
      match max_hops with
      | Some h when h < 1 || h > 16 -> Error "'hops' must be between 1 and 16"
      | _ -> Ok ()
    in
    let* query_vector = parse_float_array "query_vector" body in
    let entity_type = jstr_opt "entity_type" body in
    let vector_model_id = jstr_opt "vector_model_id" body in
    let orn_url = jstr_opt "orn_url" body in
    let keys_only = Option.value (jbool_opt "keys_only" body) ~default:false in
    let use_vectors = Option.value (jbool_opt "use_vectors" body) ~default:true in
    Ok (question, known_at, valid_at, max_hops, query_vector, entity_type, vector_model_id, orn_url, keys_only, use_vectors)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (question, known_at, valid_at, max_hops, query_vector, entity_type, vector_model_id, orn_url, keys_only, use_vectors) ->
      let sess = get_or_create_session ?cache ~use_vectors ?known_at ?valid_at ?entity_type ~vectors store in
      match Semantic_ask.ask_session ?url:orn_url ~keys_only ?max_hops ?query_vector ?vector_model_id sess ~question with
      | Error msg ->
          json_response ~status:503 ~reason:"Service Unavailable"
            (JObject [ ("error", JString msg) ])
      | Ok res -> json_response ~status:200 ~reason:"OK" (Semantic_ask.to_json res)
