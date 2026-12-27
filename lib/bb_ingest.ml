(* Pure-OCaml BotBoard (refs/heads/botboard) graph ingestor for UFS. *)

open Http_json

type summary = {
  modules : int;
  agents : int;
  cards : int;
  evidence : int;
  messages : int;
  total : int;
}

let ( let* ) = Result.bind

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> String.trim s | _ -> ""
let jlist k j = match jfield k j with Some (JArray xs) -> xs | _ -> []
let jstr_list k j = List.filter_map (function JString s -> Some (String.trim s) | _ -> None) (jlist k j)

let read_git_blob ~repo ~branch ~path =
  let cmd = Printf.sprintf "git -C %s show %s:%s 2>/dev/null"
    (Filename.quote repo) (Filename.quote branch) (Filename.quote path) in
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 16384 and tmp = Bytes.create 4096 in
  let rec loop () =
    match input ic tmp 0 (Bytes.length tmp) with
    | 0 -> ()
    | n -> Buffer.add_subbytes buf tmp 0 n; loop ()
  in
  loop ();
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> Ok (Buffer.contents buf)
  | _ -> Error (Printf.sprintf "could not read %s:%s in %s (is the botboard branch fetched?)" branch path repo)

let contains_sub ~sub hay =
  let sl = String.length sub and hl = String.length hay in
  if sl = 0 || sl > hl then false
  else
    let rec go i =
      if i + sl > hl then false
      else if String.sub hay i sl = sub then true
      else go (i + 1)
    in go 0

let short_id s = if String.length s <= 12 then s else String.sub s 0 12

let summarize_file_stems files =
  let counts = Hashtbl.create 32 in
  List.iter (fun f ->
    let base = Filename.basename f in
    let stem = try Filename.chop_extension base with _ -> base in
    let toks = String.split_on_char '_' (String.map (function '-' -> '_' | c -> Char.lowercase_ascii c) stem) in
    List.iter (fun w ->
      if String.length w >= 3 && w <> "test" && w <> "readme" && w <> "mod" then
        Hashtbl.replace counts w (1 + Option.value ~default:0 (Hashtbl.find_opt counts w))) toks) files;
  Hashtbl.fold (fun w c acc -> (w, c) :: acc) counts []
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.filteri (fun i _ -> i < 10)
  |> List.map fst

let mk_ref ~stream ~kind ~target_type ~target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = stream; target_type; target_key; target_rev = None }

let ingest_repo ?(branch = "botboard") store ~repo =
  let* raw = read_git_blob ~repo ~branch ~path:"state.json" in
  let* root = Json_parser.parse raw in
  let stream = (Disk_store.stats store).stream in
  let seq = ref 0 in
  let now_base = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
  let append ~ctr ~entity_type ~key ~title ~text ~author ~refs =
    let payload = json_to_string (JObject [ ("title", JString (Semantic_bm25.sanitize_utf8 title));
                                            ("text", JString (Semantic_bm25.sanitize_utf8 text)) ]) in
    match Disk_store.get_key store ~entity_type ~key with
    | Some f when f.Frame.kind = Frame.Live && f.payload = payload && f.refs = refs -> Ok ()
    | _ ->
        incr seq;
        let ts = Int64.add now_base (Int64.of_int !seq) in
        let inp : Disk_store.append_input = {
          request_id = Printf.sprintf "bb-ingest-%Ld-%d" now_base !seq;
          commit_ts_ms = ts; valid_from_ms = ts; valid_to_ms = None;
          entity_type; key; kind = Frame.Live; schema = "bb@1"; author;
          basis = []; refs; payload; expected_rev = None; expected_lsn = None;
        } in
        match Disk_store.append store inp with
        | Disk_store.Committed _ -> incr ctr; Ok ()
        | Disk_store.Rejected msg -> Error ("bb_ingest rejected: " ^ msg)
        | Disk_store.Unresolved { reason; _ } -> Error ("bb_ingest unresolved: " ^ reason)
  in
  let n_mod = ref 0 and n_ag = ref 0 and n_card = ref 0 and n_ev = ref 0 and n_msg = ref 0 in
  let known_cards : (string * string) list ref = ref [] in
  let known_mods : (string * string) list ref = ref [] in

  (* 1. Project modules (bb_module) *)
  let rec iter_ok f = function [] -> Ok () | x :: xs -> let* () = f x in iter_ok f xs in
  let* () = iter_ok (fun pj ->
    let pid = jstr "id" pj in
    match jfield "modules" pj with
    | Some (JObject mfs) ->
        iter_ok (fun (mname, fv) ->
          let files = match fv with JArray xs -> List.filter_map (function JString s -> Some s | _ -> None) xs | _ -> [] in
          let key = pid ^ ":" ^ mname in
          known_mods := (pid, mname) :: !known_mods;
          let stems = summarize_file_stems files in
          let topic = if stems = [] then "" else Printf.sprintf " covering %s" (String.concat ", " stems) in
          let sample_fs = List.filteri (fun i _ -> i < 12) files in
          let title = Printf.sprintf "Module %s (%s)" mname pid in
          let text = Printf.sprintf "Owns %d files%s: %s." (List.length files) topic (String.concat ", " sample_fs) in
          let file_refs =
            List.filter_map (fun f ->
              let found =
                List.find_opt (fun et -> Option.is_some (Disk_store.get_key store ~entity_type:et ~key:f))
                  [ "contract"; "code"; "test"; "doc" ]
              in
              Option.map (fun et -> mk_ref ~stream ~kind:"owns" ~target_type:et ~target_key:f) found) files
          in
          append ~ctr:n_mod ~entity_type:"bb_module" ~key ~title ~text ~author:"botboard" ~refs:file_refs
        ) mfs
    | _ -> Ok ()
  ) (jlist "projects" root) in

  (* 2. Agents (bb_agent) *)
  let* () = iter_ok (fun aj ->
    let pid = jstr "project" aj and aid = jstr "id" aj and name = jstr "name" aj and model = jstr "model" aj in
    if aid = "" then Ok ()
    else (
      let key = pid ^ ":" ^ aid in
      let title = Printf.sprintf "Agent %s (%s/%s)" (if name = "" then aid else name) pid aid in
      let m_part = if model = "" then "" else Printf.sprintf " using model %s" model in
      let text = Printf.sprintf "BotBoard participant %s (id %s)%s on project %s." (if name = "" then aid else name) aid m_part pid in
      append ~ctr:n_ag ~entity_type:"bb_agent" ~key ~title ~text ~author:aid ~refs:[])
  ) (jlist "agents" root) in

  (* 3. Cards (bb_card) with stored edges -> bb_module & bb_agent *)
  let* () = iter_ok (fun cj ->
    let pid = jstr "project" cj and cid = jstr "id" cj and title = jstr "title" cj in
    if cid = "" then Ok ()
    else (
      let acc = jstr "acceptance" cj and status = jstr "status" cj and reason = jstr "reason" cj and holding = jstr "holding" cj in
      let mods = jstr_list "modules" cj in
      let key = pid ^ ":" ^ cid in
      known_cards := (pid, cid) :: !known_cards;
      let refs =
        List.map (fun m -> mk_ref ~stream ~kind:"touches" ~target_type:"bb_module" ~target_key:(pid ^ ":" ^ m)) mods
        @ (if holding <> "" then [ mk_ref ~stream ~kind:"held_by" ~target_type:"bb_agent" ~target_key:(pid ^ ":" ^ holding) ] else [])
      in
      let parts =
        [ title ^ "." ]
        @ (if acc <> "" then [ "Acceptance: " ^ acc ^ "." ] else [])
        @ (if reason <> "" then [ "Outcome: " ^ reason ^ "." ] else [])
        @ (if mods <> [] then [ "Modules: " ^ String.concat ", " mods ^ "." ] else [])
      in
      append ~ctr:n_card ~entity_type:"bb_card" ~key ~title:(Printf.sprintf "Card %s (%s, %s)" cid pid status)
        ~text:(String.concat " " parts) ~author:(if holding = "" then "botboard" else holding) ~refs)
  ) (jlist "cards" root) in

  (* 4. Verification Evidence (bb_evidence) with stored edges -> bb_card *)
  let* () = iter_ok (fun ej ->
    let pid = jstr "project" ej and card = jstr "card" ej and chk = jstr "check" ej
    and outcome = jstr "outcome" ej and commit = jstr "commit" ej in
    if card = "" then Ok ()
    else (
      let key = Printf.sprintf "%s:%s:%s:%s" pid card chk (short_id commit) in
      let refs = [ mk_ref ~stream ~kind:"verifies" ~target_type:"bb_card" ~target_key:(pid ^ ":" ^ card) ] in
      let title = Printf.sprintf "Check %s (%s) on card %s" chk outcome card in
      let text = Printf.sprintf "Project %s verified at commit %s." pid (short_id commit) in
      append ~ctr:n_ev ~entity_type:"bb_evidence" ~key ~title ~text ~author:"botboard" ~refs)
  ) (jlist "evidence" root) in

  (* 5. Board Messages (bb_message) with stored edges -> bb_agent & mentioned bb_card *)
  let* () = iter_ok (fun mj ->
    let pid = jstr "project" mj and mid = jstr "id" mj and actor = jstr "actor" mj
    and target = jstr "target" mj and body = jstr "text" mj in
    if String.length body < 12 then Ok ()
    else (
      let msg_id = if mid <> "" then short_id mid else short_id (Digest.BLAKE256.to_hex (Digest.BLAKE256.string body)) in
      let key = pid ^ ":" ^ msg_id in
      let card_refs =
        List.filter_map (fun (cpid, cid) ->
          if cpid = pid && String.length cid >= 4 && contains_sub ~sub:cid body then
            Some (mk_ref ~stream ~kind:"mentions" ~target_type:"bb_card" ~target_key:(pid ^ ":" ^ cid))
          else None) !known_cards
      in
      let agent_ref = if actor <> "" then [ mk_ref ~stream ~kind:"authored_by" ~target_type:"bb_agent" ~target_key:(pid ^ ":" ^ actor) ] else [] in
      let refs = agent_ref @ card_refs in
      let title = Printf.sprintf "Board message (%s) %s -> %s" pid actor target in
      append ~ctr:n_msg ~entity_type:"bb_message" ~key ~title ~text:body ~author:(if actor = "" then "botboard" else actor) ~refs)
  ) (jlist "messages" root) in

  Ok { modules = !n_mod; agents = !n_ag; cards = !n_card; evidence = !n_ev; messages = !n_msg;
       total = !n_mod + !n_ag + !n_card + !n_ev + !n_msg }
