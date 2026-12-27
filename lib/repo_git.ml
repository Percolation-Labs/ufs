(* Bitemporal git commit history ingestor for UFS repository graphs. *)

open Http_json

let format_ymd ts_sec =
  let tm = Unix.gmtime (Int64.to_float ts_sec) in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let run_git_log ~repo ~limit =
  let cmd =
    Printf.sprintf
      "git -C %s log -n %d --no-merges --name-only --format='__COMMIT__\t%%H\t%%ct\t%%an\t%%s' 2>/dev/null"
      (Filename.quote repo) limit
  in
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
  | _ -> Ok ""

type commit_rec = {
  sha : string;
  ts_sec : int64;
  author : string;
  subject : string;
  files : string list;
}

let parse_git_log raw =
  let lines = String.split_on_char '\n' raw in
  let rec go cur acc = function
    | [] -> (match cur with Some c -> List.rev ({ c with files = List.rev c.files } :: acc) | None -> List.rev acc)
    | line :: rest ->
        let l = String.trim line in
        if String.starts_with ~prefix:"__COMMIT__\t" l then
          let acc = match cur with Some c -> { c with files = List.rev c.files } :: acc | None -> acc in
          match String.split_on_char '\t' l with
          | _ :: sha :: ts_s :: author :: subj_parts ->
              let ts_sec = Option.value ~default:0L (Int64.of_string_opt ts_s) in
              let subject = String.trim (String.concat " " subj_parts) in
              let short = if String.length sha > 8 then String.sub sha 0 8 else sha in
              go (Some { sha = short; ts_sec; author = String.trim author; subject; files = [] }) acc rest
          | _ -> go None acc rest
        else if l <> "" then
          match cur with
          | Some c -> go (Some { c with files = l :: c.files }) acc rest
          | None -> go None acc rest
        else go cur acc rest
  in
  go None [] lines

let ingest_git_history ?(limit = 40) store ~repo =
  if limit <= 0 then Ok 0
  else
    match run_git_log ~repo ~limit with
    | Error e -> Error e
    | Ok "" -> Ok 0
    | Ok raw ->
        let commits = parse_git_log raw in
        let stream = (Disk_store.stats store).stream in
        let seq = ref 0 and added = ref 0 in
        let now_base = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
        let lookup_node f =
          List.find_opt (fun et -> Option.is_some (Disk_store.get_key store ~entity_type:et ~key:f))
            [ "contract"; "code"; "test"; "example" ]
        in
        let rec loop = function
          | [] -> Ok !added
          | c :: rest ->
              let refs =
                List.filter_map (fun f ->
                  Option.map (fun et ->
                    { Frame.edge_kind = "modified"; target_stream = stream;
                      target_type = et; target_key = f; target_rev = None }) (lookup_node f)) c.files
                |> List.filteri (fun i _ -> i < 20)
              in
              let date_s = format_ymd c.ts_sec in
              let sample = List.filteri (fun i _ -> i < 10) c.files in
              let title = Printf.sprintf "Commit %s (%s): %s" c.sha date_s c.subject in
              let text =
                Printf.sprintf "Git commit %s by %s on %s: %s. Modified %d file%s: %s."
                  c.sha c.author date_s c.subject (List.length c.files)
                  (if List.length c.files = 1 then "" else "s") (String.concat ", " sample)
              in
              let payload = json_to_string (JObject [
                ("title", JString (Semantic_bm25.sanitize_utf8 title));
                ("text", JString (Semantic_bm25.sanitize_utf8 text));
                ("sha", JString c.sha); ("date", JString date_s);
                ("subject", JString (Semantic_bm25.sanitize_utf8 c.subject));
                ("files", JArray (List.map (fun s -> JString s) sample));
              ]) in
              match Disk_store.get_key store ~entity_type:"commit" ~key:c.sha with
              | Some f when f.Frame.kind = Frame.Live && f.payload = payload && f.refs = refs -> loop rest
              | _ ->
                  incr seq;
                  let valid_from_ms = if c.ts_sec > 0L then Int64.mul c.ts_sec 1000L else now_base in
                  let inp : Disk_store.append_input = {
                    request_id = Printf.sprintf "git-ingest-%s-%Ld-%d" c.sha now_base !seq;
                    commit_ts_ms = Int64.add now_base (Int64.of_int !seq);
                    valid_from_ms; valid_to_ms = None;
                    entity_type = "commit"; key = c.sha; kind = Frame.Live;
                    schema = "git@1"; author = (if c.author = "" then "git" else c.author);
                    basis = []; refs; payload; expected_rev = None; expected_lsn = None;
                  } in
                  match Disk_store.append store inp with
                  | Disk_store.Committed _ -> incr added; loop rest
                  | Disk_store.Rejected msg -> Error ("repo_git rejected: " ^ msg)
                  | Disk_store.Unresolved { reason; _ } -> Error ("repo_git unresolved: " ^ reason)
        in
        loop commits
