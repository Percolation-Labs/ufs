(* Multi-language pure-OCaml static source analyzer for repository graph ingestion. *)

type file_summary = {
  lang : string; module_name : string; line_count : int; purpose : string;
  exports : string list; export_lines : (string * int) list; routes : string list;
  errors : string list; deps : string list; test_cases : string list;
}

let is_code_ext ext =
  match String.lowercase_ascii ext with
  | ".ml" | ".mli" | ".py" | ".ts" | ".tsx" | ".js" | ".mjs" | ".rs" | ".go" | ".sql" | ".sh" -> true
  | _ -> false

let lang_of_ext ext =
  match String.lowercase_ascii ext with
  | ".ml" -> "ocaml" | ".mli" -> "ocaml-sig" | ".py" -> "python"
  | ".ts" | ".tsx" -> "typescript" | ".js" | ".mjs" -> "javascript"
  | ".rs" -> "rust" | ".go" -> "go" | ".sql" -> "sql" | ".sh" -> "shell" | _ -> "text"

let find_sub ~sub hay =
  let sl = String.length sub and hl = String.length hay in
  if sl = 0 || sl > hl then None
  else
    let rec go i = if i + sl > hl then None else if String.sub hay i sl = sub then Some i else go (i + 1) in
    go 0

let contains_sub ~sub hay = Option.is_some (find_sub ~sub hay)

let is_contract_path rel =
  let l = String.lowercase_ascii rel in
  Filename.check_suffix l ".mli" || String.starts_with ~prefix:"protocol/" l
  || contains_sub ~sub:"/protocol/" l || Filename.basename l = "project.json" || Filename.basename l = "contracts.md"

let is_test_path rel =
  let l = String.lowercase_ascii rel and b = Filename.basename (String.lowercase_ascii rel) in
  String.starts_with ~prefix:"test/" l || String.starts_with ~prefix:"tests/" l
  || contains_sub ~sub:"/test/" l || contains_sub ~sub:"/tests/" l
  || String.starts_with ~prefix:"test_" b || contains_sub ~sub:"_test." b || contains_sub ~sub:".test." b

let is_entrypoint_path rel =
  let l = String.lowercase_ascii rel in
  (String.starts_with ~prefix:"bin/" l || String.starts_with ~prefix:"cli/" l)
  && not (is_test_path l) && is_code_ext (Filename.extension l)

let module_name_of_path rel =
  let base = Filename.basename rel in
  let stem = try Filename.chop_extension base with _ -> base in
  if stem = "" then "" else String.capitalize_ascii stem

let is_ident_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\''

let is_mod_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'

let dedup_take ~limit xs =
  let seen = Hashtbl.create 16 and out = ref [] in
  List.iter (fun x ->
    let x = String.trim x in
    if x <> "" && List.length !out < limit && not (Hashtbl.mem seen x) then (Hashtbl.add seen x (); out := x :: !out)) xs;
  List.rev !out

let dedup_pairs ~limit xs =
  let seen = Hashtbl.create 16 and out = ref [] in
  List.iter (fun (k, ln) ->
    let k = String.trim k in
    if k <> "" && List.length !out < limit && not (Hashtbl.mem seen k) then (Hashtbl.add seen k (); out := (k, ln) :: !out)) xs;
  List.rev !out

let extract_quoted_after s pos =
  let n = String.length s in
  let rec find_q i =
    if i >= n || i > pos + 44 then None
    else if s.[i] = '"' || s.[i] = '\'' then
      let q = s.[i] and buf = Buffer.create 48 in
      let rec read j =
        if j >= n || Buffer.length buf >= 64 then Buffer.contents buf
        else if s.[j] = '\\' && j + 1 < n then (Buffer.add_char buf s.[j + 1]; read (j + 2))
        else if s.[j] = q then Buffer.contents buf
        else (Buffer.add_char buf s.[j]; read (j + 1))
      in Some (read (i + 1))
    else find_q (i + 1)
  in find_q pos

let take_ident s pos =
  let n = String.length s and i = ref pos in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done;
  let start = !i in
  while !i < n && is_ident_char s.[!i] do incr i done;
  if !i > start then Some (String.sub s start (!i - start)) else None

let find_ml_comment_end s =
  let n = String.length s in
  let rec go j = if j + 1 >= n then None else if s.[j] = '*' && s.[j + 1] = ')' then Some j else go (j + 1) in
  go 0

let extract_top_comment ~lang lines =
  let buf = Buffer.create 200 in
  let add_clean s =
    let t = String.trim s in
    if t <> "" && not (String.starts_with ~prefix:"#!" t) then (
      if Buffer.length buf > 0 then Buffer.add_char buf ' ';
      Buffer.add_string buf t)
  in
  let rec scan_ml in_cmt n_lines = function
    | [] -> () | _ when n_lines > 14 || Buffer.length buf > 240 -> ()
    | line :: rest ->
        let t = String.trim line in
        if not in_cmt then (
          if t = "" then scan_ml false (n_lines + 1) rest
          else if String.starts_with ~prefix:"(*" t then (
            let start = if String.starts_with ~prefix:"(**" t then 3 else 2 in
            let body = String.sub t start (String.length t - start) in
            match find_ml_comment_end body with
            | Some i -> add_clean (String.sub body 0 i); scan_ml false (n_lines + 1) rest
            | None -> add_clean body; scan_ml true (n_lines + 1) rest))
        else (
          match find_ml_comment_end t with
          | Some i -> add_clean (String.sub t 0 i); scan_ml false (n_lines + 1) rest
          | None ->
              let cleaned = if String.starts_with ~prefix:"*" t then String.sub t 1 (String.length t - 1) else t in
              add_clean cleaned; scan_ml true (n_lines + 1) rest)
  in
  let rec scan_prefix pfx n_lines = function
    | [] -> () | _ when n_lines > 12 || Buffer.length buf > 240 -> ()
    | line :: rest ->
        let t = String.trim line in
        if t = "" && Buffer.length buf = 0 then scan_prefix pfx (n_lines + 1) rest
        else if String.starts_with ~prefix:pfx t then (
          add_clean (String.sub t (String.length pfx) (String.length t - String.length pfx));
          scan_prefix pfx (n_lines + 1) rest)
  in
  (match lang with
  | "ocaml" | "ocaml-sig" -> scan_ml false 0 lines
  | "python" | "shell" -> scan_prefix "#" 0 lines
  | "sql" -> scan_prefix "--" 0 lines | _ -> scan_prefix "//" 0 lines);
  Semantic_bm25.normalize_ws (Buffer.contents buf)

let stdlib_mods =
  let tbl = Hashtbl.create 64 in
  List.iter (fun m -> Hashtbl.add tbl m ())
    [ "Array"; "Atomic"; "Bigarray"; "Bool"; "Buffer"; "Bytes"; "Char"; "Digest"; "Domain";
      "Either"; "Filename"; "Float"; "Format"; "Fun"; "Hashtbl"; "In_channel"; "Int"; "Int32";
      "Int64"; "Lazy"; "List"; "Map"; "Marshal"; "Mutex"; "Nativeint"; "Obj"; "Option";
      "Out_channel"; "Printexc"; "Printf"; "Queue"; "Random"; "Result"; "Scanf"; "Seq"; "Set";
      "Stack"; "Stdlib"; "String"; "Sys"; "Thread"; "Unix"; "Condition"; "Semaphore";
      "Ok"; "Error"; "Some"; "None"; "True"; "False"; "Not_found"; "End_of_file"; "Failure";
      "Invalid_argument"; "Sys_error"; "Unix_error"; "Exit"; "Assert_failure" ];
  tbl

let scan_ocaml_refs line acc =
  let n = String.length line in
  let rec go i acc =
    if i >= n then acc
    else if line.[i] >= 'A' && line.[i] <= 'Z' && (i = 0 || not (is_mod_char line.[i - 1])) then (
      let j = ref (i + 1) in
      while !j < n && is_mod_char line.[!j] do incr j done;
      if !j < n && line.[!j] = '.' && !j - i >= 2 then (
        let m = String.sub line i (!j - i) in
        go (!j + 1) (if Hashtbl.mem stdlib_mods m then acc else m :: acc))
      else go !j acc)
    else go (i + 1) acc
  in go 0 acc

let is_route_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '/' || c = '_' || c = '-'

let scan_routes_and_attrs line routes =
  let routes = ref routes and n = String.length line in
  let rec scan_slash i =
    if i + 4 >= n then ()
    else if line.[i] = '/' && (i = 0 || not (is_route_char line.[i - 1]))
            && (String.starts_with ~prefix:"/v1/" (String.sub line i (n - i))
                || String.starts_with ~prefix:"/api/" (String.sub line i (n - i))) then (
      let j = ref (i + 1) in
      while !j < n && is_route_char line.[!j] do incr j done;
      let r = String.sub line i (!j - i) in
      if String.length r >= 5 && not (String.ends_with ~suffix:"/" r) then routes := r :: !routes;
      scan_slash !j)
    else scan_slash (i + 1)
  in
  scan_slash 0;
  List.iter (fun pat -> if contains_sub ~sub:pat line then routes := pat :: !routes)
    [ "let%universal"; "let%workflow"; "[@@execution"; "[@@topic"; "[@@subscribe"; "[@@grant"; "[@@retry"; "[@@schedule"; "[@@idempotent" ];
  if contains_sub ~sub:"Extension." line || contains_sub ~sub:"Attribute.declare" line || contains_sub ~sub:"ppx" (String.lowercase_ascii line) then
    List.iter (fun (pat, tag) -> if contains_sub ~sub:pat line then routes := tag :: !routes)
      [ ("\"universal\"", "PPX let%universal"); ("\"workflow\"", "PPX let%workflow");
        ("\"execution\"", "PPX [@@execution]"); ("\"topic\"", "PPX [@@topic]");
        ("\"subscribe\"", "PPX [@@subscribe]"); ("\"retry\"", "PPX [@@retry]");
        ("\"grant\"", "PPX [@@grant]"); ("\"policy\"", "PPX [@@@policy]") ];
  !routes

let is_clean_error_msg msg =
  let t = String.trim msg in
  let n = String.length t in
  n >= 8 && not (String.starts_with ~prefix:"/" t)
  && not (String.ends_with ~suffix:"'" t)
  && not (String.ends_with ~suffix:":" t)
  && String.contains t ' '

let scan_errors line errs =
  let errs = ref errs in
  List.iter (fun pat ->
    match find_sub ~sub:pat line with
    | Some idx -> (
        match extract_quoted_after line (idx + String.length pat - 1) with
        | Some msg when is_clean_error_msg msg -> errs := String.trim msg :: !errs
        | _ -> ())
    | None -> ())
    [ "Error ("; "Error \""; "failwith "; "invalid_arg "; "bad_request "; "forbidden"; "Rejected "; "Unresolved "; "raise (" ];
  List.iter (fun (pat, tag) -> if contains_sub ~sub:pat line then errs := tag :: !errs)
    [ ("~status:403", "HTTP 403 Forbidden"); ("~status:409", "HTTP 409 Conflict");
      ("~status:410", "HTTP 410 Gone"); ("~status:503", "HTTP 503 Unavailable");
      ("status_code=403", "HTTP 403"); ("status_code=409", "HTTP 409"); ("status_code=422", "HTTP 422") ];
  !errs

let analyze ~path ~content =
  let lang = lang_of_ext (Filename.extension path) and mod_name = module_name_of_path path in
  let lines = String.split_on_char '\n' content in
  let purpose = extract_top_comment ~lang lines in
  let exports = ref [] and exp_lines = ref [] and routes = ref [] and errors = ref [] and deps = ref [] and tests = ref [] in
  let add_exp ln id = exports := id :: !exports; exp_lines := (id, ln) :: !exp_lines in
  let is_ppx_file = String.starts_with ~prefix:"ppx_" (String.lowercase_ascii (Filename.basename path)) in
  List.iteri (fun idx line ->
    let ln = idx + 1 and t = String.trim line in
    routes := scan_routes_and_attrs t !routes;
    if is_ppx_file then
      List.iter (fun (pat, tag) -> if contains_sub ~sub:pat t then routes := tag :: !routes)
        [ ("\"universal\"", "PPX let%universal"); ("\"workflow\"", "PPX let%workflow");
          ("\"topic\"", "PPX [@@topic]"); ("\"subscribe\"", "PPX [@@subscribe]"); ("\"execution\"", "PPX [@@execution]") ];
    errors := scan_errors t !errors;
    match lang with
    | "ocaml" | "ocaml-sig" ->
        if String.starts_with ~prefix:"open " t then
          (match take_ident t 5 with Some m when not (Hashtbl.mem stdlib_mods m) -> deps := m :: !deps | _ -> ());
        deps := scan_ocaml_refs t !deps;
        if String.starts_with ~prefix:"val " line then (match take_ident line 4 with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"type " line then (match take_ident line 5 with Some id when id <> "t" -> add_exp ln ("type " ^ id) | _ -> ())
        else if String.starts_with ~prefix:"exception " line then
          (match take_ident line 10 with Some id -> add_exp ln ("exn " ^ id); errors := ("exception " ^ id) :: !errors | _ -> ())
        else if String.starts_with ~prefix:"let " line && not (String.starts_with ~prefix:"let (" line) && not (String.starts_with ~prefix:"let _" line) then (
          let off = if String.starts_with ~prefix:"let rec " line then 8 else 4 in
          match take_ident line off with
          | Some id when id <> "in" -> add_exp ln id; if String.starts_with ~prefix:"test_" id then tests := id :: !tests
          | _ -> ())
        else if String.starts_with ~prefix:"module " line then (match take_ident line 7 with Some id -> add_exp ln ("module " ^ id) | _ -> ());
        if contains_sub ~sub:"test_case \"" t || contains_sub ~sub:"run_test \"" t then
          (match extract_quoted_after t 0 with Some tc -> tests := tc :: !tests | None -> ())
    | "python" ->
        if String.starts_with ~prefix:"def " t then
          (match take_ident t 4 with Some id -> if String.starts_with ~prefix:"test_" id then tests := id :: !tests else if not (String.starts_with ~prefix:"_" id) then add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"class " t then (match take_ident t 6 with Some id -> add_exp ln ("class " ^ id) | _ -> ())
        else if String.starts_with ~prefix:"from " t then
          (let rest = String.sub t 5 (String.length t - 5) in
           match String.split_on_char ' ' rest with m :: _ -> deps := (List.hd (List.rev (String.split_on_char '.' m))) :: !deps | [] -> ())
        else if String.starts_with ~prefix:"import " t then (match take_ident t 7 with Some m -> deps := m :: !deps | _ -> ())
    | "typescript" | "javascript" ->
        if String.starts_with ~prefix:"export function " t then (match take_ident t 16 with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"export const " t then (match take_ident t 13 with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"export type " t || String.starts_with ~prefix:"export interface " t then
          (match take_ident t (if String.starts_with ~prefix:"export type " t then 12 else 17) with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"import " t then
          (match find_sub ~sub:"from " t with Some fi -> (match extract_quoted_after t (fi + 4) with Some m -> deps := m :: !deps | None -> ()) | None -> ())
    | "rust" ->
        if String.starts_with ~prefix:"pub fn " t then (match take_ident t 7 with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"pub struct " t || String.starts_with ~prefix:"pub enum " t then
          (match take_ident t (if String.starts_with ~prefix:"pub struct " t then 11 else 9) with Some id -> add_exp ln id | _ -> ())
        else if String.starts_with ~prefix:"mod " t then (match take_ident t 4 with Some m -> deps := m :: !deps | _ -> ())
        else if String.starts_with ~prefix:"use crate::" t then (match take_ident t 11 with Some m -> deps := m :: !deps | _ -> ())
    | "sql" -> if contains_sub ~sub:"CREATE TABLE" (String.uppercase_ascii t) then add_exp ln t
    | _ -> ()
  ) lines;
  let deps_clean = List.filter (fun m -> String.lowercase_ascii m <> String.lowercase_ascii mod_name) (List.rev !deps) in
  { lang; module_name = mod_name; line_count = List.length lines; purpose;
    exports = dedup_take ~limit:14 (List.rev !exports); export_lines = dedup_pairs ~limit:24 (List.rev !exp_lines);
    routes = dedup_take ~limit:10 (List.rev !routes); errors = dedup_take ~limit:8 (List.rev !errors);
    deps = dedup_take ~limit:18 deps_clean; test_cases = dedup_take ~limit:12 (List.rev !tests) }

let human_lang = function
  | "ocaml" | "ocaml-sig" -> "OCaml" | "python" -> "Python" | "typescript" -> "TypeScript"
  | "javascript" -> "JavaScript" | "rust" -> "Rust" | "go" -> "Go" | "sql" -> "SQL" | "shell" -> "Shell" | s -> s

let format_concise_text ?contract_purpose ?(is_example = false) ~rel_path ~is_contract ~is_test (s : file_summary) =
  let role = if is_example then "example file" else if is_contract then "interface contract" else if is_test then "test suite" else "source module" in
  let verb = if is_example then "demonstrates" else "implements" in
  let lang_lbl = human_lang s.lang in
  let eff_purpose = if s.purpose <> "" then s.purpose else Option.value ~default:"" contract_purpose in
  let head =
    if eff_purpose <> "" then
      Printf.sprintf "The %s %s %s (module %s) %s %s" lang_lbl role rel_path s.module_name verb eff_purpose
    else
      Printf.sprintf "The %s %s %s (module %s, %d lines) lives in %s." lang_lbl role rel_path s.module_name s.line_count (Filename.dirname rel_path)
  in
  let parts = ref [ head ] in
  if (not is_example) && s.routes <> [] then parts := ("It exposes " ^ String.concat ", " s.routes ^ ".") :: !parts;
  if s.exports <> [] then parts := ("It defines " ^ String.concat ", " (List.filteri (fun i _ -> i < 10) s.exports) ^ ".") :: !parts;
  if s.test_cases <> [] then parts := ("It verifies " ^ String.concat ", " (List.filteri (fun i _ -> i < 8) s.test_cases) ^ ".") :: !parts;
  if s.errors <> [] then parts := ("Failure conditions include: " ^ String.concat "; " (List.filteri (fun i _ -> i < 5) s.errors) ^ ".") :: !parts;
  if s.deps <> [] then parts := ("It depends on " ^ String.concat ", " (List.filteri (fun i _ -> i < 10) s.deps) ^ ".") :: !parts;
  String.concat " " (List.rev !parts)
