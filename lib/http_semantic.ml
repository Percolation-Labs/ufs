(* HTTP handlers for POST /v1/semantic/join and POST /v1/semantic/expand.
   Always requires a budget; optionally materializes accepted matches to UFS. *)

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

let jfloat_opt k j =
  match jfield k j with
  | None | Some JNull -> Ok None
  | Some (JFloat f) -> Ok (Some f)
  | Some (JInt n) -> Ok (Some (Int64.to_float n))
  | _ -> Error ("field '" ^ k ^ "' must be number")

let parse_string_list k j =
  match jfield k j with
  | None | Some JNull -> Ok []
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | JString s :: rest -> let t = String.trim s in loop (if t = "" then acc else t :: acc) rest
        | _ -> Error ("field '" ^ k ^ "' must be array of strings")
      in
      loop [] xs
  | _ -> Error ("field '" ^ k ^ "' must be array of strings")

let parse_entity_refs k j =
  match jfield k j with
  | None | Some JNull -> Ok []
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | item :: rest -> (
            match (jstr_opt "entity_type" item, jstr_opt "type" item, jstr_opt "key" item) with
            | Some t, _, Some key | None, Some t, Some key ->
                loop ({ Semantic_join.entity_type = t; key } :: acc) rest
            | _ -> Error ("each item in '" ^ k ^ "' must have 'entity_type' (or 'type') and 'key'"))
      in
      loop [] xs
  | _ -> Error ("field '" ^ k ^ "' must be array of entity refs")

let parse_set_spec name j =
  match jfield name j with
  | None | Some JNull -> Error ("missing required '" ^ name ^ "' set specification")
  | Some (JObject _ as obj) ->
      let entity_type = match jstr_opt "entity_type" obj with Some _ as t -> t | None -> jstr_opt "type" obj in
      let field = jstr_opt "field" obj and value = jstr_opt "value" obj and query = jstr_opt "query" obj in
      let* () = match (field, value) with Some _, None | None, Some _ -> Error (name ^ ": 'field' and 'value' must be supplied together") | _ -> Ok () in
      let* keys = parse_entity_refs "keys" obj in
      Ok { Semantic_join.entity_type; field; value; query; keys }
  | Some _ -> Error ("field '" ^ name ^ "' must be an object")

let parse_budget ~default_rounds j =
  match jfield "budget" j with
  | None | Some JNull ->
      Error "missing required 'budget' object (semantic joins and expansions must always supply a budget)"
  | Some (JObject _ as b) ->
      let* max_judgements =
        match jint_opt "max_judgements" b with
        | Ok (Some n) -> Ok n
        | Ok None -> Error "budget requires 'max_judgements' (positive integer)"
        | Error e -> Error e
      in
      let* max_frontier = Result.map (Option.value ~default:32) (jint_opt "max_frontier" b) in
      let* max_rounds = Result.map (Option.value ~default:default_rounds) (jint_opt "max_rounds" b) in
      let* max_candidates_per_row = Result.map (Option.value ~default:64) (jint_opt "max_candidates_per_row" b) in
      Semantic_join.validate_budget { max_judgements; max_frontier; max_rounds; max_candidates_per_row }
  | Some _ -> Error "field 'budget' must be an object"

let parse_judge j =
  let* min_prob = Result.map (Option.value ~default:0.5) (jfloat_opt "min_probability" j) in
  if min_prob < 0.0 || min_prob > 1.0 then Error "min_probability must be in [0.0, 1.0]"
  else
    let env_auth () = match Sys.getenv_opt "JEV_API_KEY" with Some k when String.trim k <> "" -> Some ("Bearer " ^ String.trim k) | _ -> None in
    let default_model = Option.value (Sys.getenv_opt "UFS_DECISION_MODEL") ~default:"jev-1.14.0" in
    match jfield "evaluator" j with
    | None | Some JNull -> (
        match Sys.getenv_opt "UFS_DECISION_URL" with
        | Some u when String.trim u <> "" ->
            Ok (Semantic_judge.Http { url = String.trim u; model = default_model; min_probability = min_prob; timeout_s = 15.0; batch_size = Semantic_judge.default_batch_size; auth_header = env_auth () })
        | _ -> Ok (Semantic_judge.Lexical { min_probability = min_prob }))
    | Some (JObject _ as ev) -> (
        let* batch_size = Result.map (Option.value ~default:Semantic_judge.default_batch_size) (jint_opt "batch_size" ev) in
        if batch_size < 1 || batch_size > 64 then Error "evaluator.batch_size must be between 1 and 64"
        else
          let* timeout_s = Result.map (Option.value ~default:15.0) (jfloat_opt "timeout_s" ev) in
          let model = Option.value (jstr_opt "model" ev) ~default:default_model in
          match Option.map String.lowercase_ascii (jstr_opt "type" ev) with
          | None | Some "lexical" -> Ok (Semantic_judge.Lexical { min_probability = min_prob })
          | Some "jev" ->
              let url = match jstr_opt "url" ev with Some u -> u | None -> Option.value (Sys.getenv_opt "UFS_DECISION_URL") ~default:Semantic_judge.default_jev_url in
              Ok (Semantic_judge.Jev { url; model; min_probability = min_prob; timeout_s; batch_size; auth_header = env_auth () })
          | Some "orn" ->
              let* ep = Orn_client.ensure_ready ?url:(jstr_opt "url" ev) () in
              Ok (Semantic_judge.Http { url = ep.url ^ "/v1/judge"; model = ep.model; min_probability = min_prob; timeout_s; batch_size; auth_header = None })
          | Some "http" -> (
              match (match jstr_opt "url" ev with Some _ as u -> u | None -> Sys.getenv_opt "UFS_DECISION_URL") with
              | None -> Error "evaluator.type='http' requires 'url' or UFS_DECISION_URL"
              | Some url -> Ok (Semantic_judge.Http { url; model; min_probability = min_prob; timeout_s; batch_size; auth_header = env_auth () }))
          | Some other -> Error ("unsupported evaluator type: " ^ other))
    | Some _ -> Error "field 'evaluator' must be an object"

let parse_sink j =
  match jfield "sink" j with
  | None | Some JNull -> Ok None
  | Some (JObject _ as s) -> (
      match jstr_opt "entity_type" s with
      | None -> Error "sink requires 'entity_type'"
      | Some entity_type ->
          Ok (Some { Semantic_join.entity_type;
                     schema = Option.value (jstr_opt "schema" s) ~default:"semantic_judgement@1";
                     author = Option.value (jstr_opt "author" s) ~default:"semantic_join";
                     left_edge_kind = Option.value (jstr_opt "left_edge_kind" s) ~default:"semantic_left";
                     right_edge_kind = Option.value (jstr_opt "right_edge_kind" s) ~default:"semantic_right" }))
  | Some _ -> Error "field 'sink' must be an object"

let parse_direction j =
  match Option.map String.lowercase_ascii (jstr_opt "direction" j) with
  | None | Some "out" -> Ok Graph_walk.Out | Some "in" -> Ok Graph_walk.In | Some "both" -> Ok Graph_walk.Both
  | Some other -> Error ("invalid direction '" ^ other ^ "' (expected out, in, or both)")

let parse_policy_opt j =
  match Option.map String.lowercase_ascii (jstr_opt "policy" j) with
  | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
  | Some "suppress" -> Ok Reconstruct.Suppress
  | Some other -> Error ("invalid policy '" ^ other ^ "'")

let row_brief ~include_payload (r : Reconstruct.rel_row) =
  let extra = if include_payload then [ ("payload", match Json_parser.parse r.payload with Ok j -> j | Error _ -> JString r.payload) ] else [] in
  JObject ([ ("entity_type", JString r.entity_type); ("key", JString r.key); ("rev", JInt r.rev); ("lsn", JInt r.lsn) ] @ extra)

let ref_to_json (r : Semantic_join.entity_ref) =
  JObject [ ("entity_type", JString r.entity_type); ("key", JString r.key) ]

let match_to_json ~include_payload (m : Semantic_join.matched_pair) =
  let fields =
    [
      ("left", row_brief ~include_payload m.left);
      ("right", row_brief ~include_payload m.right);
      ("criterion", JString m.criterion);
      ("label", JString m.verdict.label);
      ("probability", JFloat m.verdict.probability);
      ("model", JString m.verdict.model);
      ("candidate_score", JFloat m.candidate_score);
      ("hop", JInt (Int64.of_int m.hop));
      ("via", JString m.via);
    ]
    @ match m.path_confirmed with None -> [] | Some b -> [ ("path_confirmed", JBool b) ]
  in
  JObject fields

let actor_can_write = function
  | None -> true
  | Some (a : Grant_auth.actor) -> List.mem "recollect:write" a.scopes

let materialize_sink backend ~default_stream sink_opt res =
  match sink_opt with
  | None -> Ok None
  | Some sink ->
      let inputs = Semantic_join.sink_inputs ~default_stream ~now_ms:(now_ms ()) sink res in
      if inputs = [] then Ok (Some (0, []))
      else
        let outcomes = backend.append_batch ~atomic:true inputs in
        let committed = ref 0 and keys = ref [] and err = ref None in
        List.iter2
          (fun (inp : Disk_store.append_input) out ->
            match out with
            | Disk_store.Committed _ ->
                incr committed;
                keys := inp.key :: !keys
            | Disk_store.Rejected msg -> err := Some msg
            | Disk_store.Unresolved { reason; _ } -> err := Some reason)
          inputs outcomes;
        match !err with
        | Some msg -> Error msg
        | None -> Ok (Some (!committed, List.rev !keys))

let build_walk ?cache store ~known_at ~valid_at ~retraction_policy =
  let c = match cache with Some c -> c | None -> Snapshot_cache.create ~max_entries:1 () in
  (Snapshot_cache.get_walk c store ~known_at ~valid_at ~retraction_policy).walk

let format_result ~mode ~include_payload ~sink_res (res : Semantic_join.run_result) =
  let sink_fields =
    match sink_res with
    | None -> []
    | Some (n, keys) ->
        [ ("sink_committed", JInt (Int64.of_int n)); ("sink_keys", JArray (List.map (fun k -> JString k) keys)) ]
  in
  json_response ~status:200 ~reason:"OK"
    (JObject
       ([
          ("mode", JString mode);
          ("known_at", JInt res.known_at);
          ("valid_at", JInt res.valid_at);
          ("canonical_hash", JString res.canonical_hash);
          ("judgements_used", JInt (Int64.of_int res.judgements_used));
          ("evaluator_calls", JInt (Int64.of_int res.evaluator_calls));
          ("candidates_considered", JInt (Int64.of_int res.candidates_considered));
          ("rounds_completed", JInt (Int64.of_int res.rounds_completed));
          ("budget_exhausted", JBool res.budget_exhausted);
          ("fixpoint_reached", JBool res.fixpoint_reached);
          ("match_count", JInt (Int64.of_int (List.length res.matches)));
          ("matches", JArray (List.map (match_to_json ~include_payload) res.matches));
          ("deferred", JArray (List.map ref_to_json res.deferred));
          ("visited", JArray (List.map ref_to_json res.visited));
        ]
       @ sink_fields))

let parse_common ~default_rounds st body =
  let* criterion = match jstr_opt "criterion" body with Some c -> Ok c | None -> Error "missing required 'criterion'" in
  let* budget = parse_budget ~default_rounds body in
  let* judge = parse_judge body in
  let* sink = parse_sink body in
  let* candidate_threshold = jfloat_opt "candidate_threshold" body in
  let* known_opt = jint64_opt "known_at" body in
  let* valid_opt = jint64_opt "valid_at" body in
  let* policy = parse_policy_opt body in
  let include_payload = Option.value (jbool_opt "include_payload" body) ~default:false in
  Ok (criterion, budget, judge, sink, candidate_threshold,
      Option.value known_opt ~default:st.Disk_store.committed_lsn,
      Option.value valid_opt ~default:Int64.max_int, policy, include_payload)

let run_with_sink_guard ~mode ~default_stream ~include_payload ~actor ~sink backend run =
  if Option.is_some sink && not (actor_can_write actor) then
    json_response ~status:403 ~reason:"Forbidden" (JObject [ ("error", JString "sink requires recollect:write grant") ])
  else
    match run () with
    | Error msg -> bad_request msg
    | Ok res -> (
        match materialize_sink backend ~default_stream sink res with
        | Error msg -> json_response ~status:503 ~reason:"Service Unavailable" (JObject [ ("error", JString msg) ])
        | Ok sink_res -> format_result ~mode ~include_payload ~sink_res res)

let handle_semantic_join ?cache ?actor backend store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* body = Json_parser.parse req.body in
    let* left = parse_set_spec "left" body in
    let* right = parse_set_spec "right" body in
    let* common = parse_common ~default_rounds:1 st body in
    Ok (left, right, common)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (left, right, (criterion, budget, judge, sink, candidate_threshold, known_at, valid_at, policy, include_payload)) ->
      run_with_sink_guard ~mode:"semantic_join" ~default_stream:st.stream ~include_payload ~actor ~sink backend (fun () ->
          let widx = build_walk ?cache store ~known_at ~valid_at ~retraction_policy:policy in
          Semantic_join.run_join widx
            { left; right; criterion; candidate_threshold; budget; judge; known_at; valid_at; include_payload })

let handle_semantic_expand ?cache ?actor backend store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* body = Json_parser.parse req.body in
    let* deferred_in = parse_entity_refs "deferred" body in
    let* visited_in = parse_entity_refs "visited" body in
    let* seed =
      match jfield "seed" body with
      | None | Some JNull when deferred_in <> [] ->
          Ok { Semantic_join.entity_type = None; field = None; value = None; query = None; keys = [] }
      | _ -> parse_set_spec "seed" body
    in
    let* policies = match jfield "policies" body with None | Some JNull -> Ok None | _ -> Result.map Option.some (parse_set_spec "policies" body) in
    let* direction = parse_direction body in
    let* edge_kinds = parse_string_list "edge_kinds" body in
    let* common = parse_common ~default_rounds:3 st body in
    let target_type = jstr_opt "target_type" body in
    let use_stored_edges = Option.value (jbool_opt "use_stored_edges" body) ~default:true in
    let confirm_long_paths = Option.value (jbool_opt "confirm_long_paths" body) ~default:true in
    Ok (seed, deferred_in, visited_in, policies, target_type, use_stored_edges, direction, edge_kinds, confirm_long_paths, common)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (seed, deferred_in, visited_in, policies, target_type, use_stored_edges, direction, edge_kinds, confirm_long_paths,
        (criterion, budget, judge, sink, candidate_threshold, known_at, valid_at, policy, include_payload)) ->
      run_with_sink_guard ~mode:"semantic_expand" ~default_stream:st.stream ~include_payload ~actor ~sink backend (fun () ->
          let widx = build_walk ?cache store ~known_at ~valid_at ~retraction_policy:policy in
          Semantic_expand.run_expand widx
            { seed; deferred_in; visited_in; policies; target_type; criterion; use_stored_edges; direction;
              edge_kinds; candidate_threshold; confirm_long_paths; budget; judge; known_at; valid_at; include_payload })
