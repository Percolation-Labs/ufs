(* Enforces the culture file limit: an OCaml source over [limit] lines needs a
   recorded exception (path, ceiling, owner, reason) and may not grow past its
   ceiling; an exception that no longer applies must be removed. *)

let limit = 300

(* Build-generated modules: their sources are the files they are made from. *)
let generated = [ "projector_source.ml"; "http_console.ml" ]

let lines path =
  In_channel.with_open_bin path In_channel.input_all
  |> String.split_on_char '\n'
  |> List.length
  |> fun n -> n - 1

let sources dir =
  if not (Sys.file_exists dir) then []
  else
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".ml" || Filename.check_suffix f ".mli")
    |> List.map (Filename.concat dir)

let exceptions file =
  In_channel.with_open_bin file In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
         let line = String.trim line in
         if line = "" || line.[0] = '#' then None
         else
           match String.split_on_char ' ' line |> List.filter (( <> ) "") with
           | path :: ceiling :: owner :: (_ :: _ as reason) ->
               Some (path, int_of_string ceiling, owner, String.concat " " reason)
           | _ -> failwith ("malformed exception line: " ^ line))

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
  | _ -> false

let contains_module_ref hay mod_name =
  let hlen = String.length hay and mlen = String.length mod_name in
  let rec loop i =
    if i + mlen > hlen then false
    else if String.sub hay i mlen = mod_name then
      let before_ok = i = 0 || not (is_ident_char hay.[i - 1]) in
      let after_ok = i + mlen = hlen || not (is_ident_char hay.[i + mlen]) in
      if before_ok && after_ok then true else loop (i + 1)
    else loop (i + 1)
  in
  loop 0

let () =
  let root = Sys.argv.(1) and table = Sys.argv.(2) in
  let dirs = [ "lib"; "lib/model"; "bin"; "tools"; "test" ] in
  let files =
    List.concat_map (fun d -> sources (Filename.concat root d)) dirs
    |> List.filter (fun p -> not (List.mem (Filename.basename p) generated))
  in
  let rel p = String.sub p (String.length root + 1) (String.length p - String.length root - 1) in
  let recorded = exceptions table in
  let errors = ref [] in
  let fail fmt = Printf.ksprintf (fun s -> errors := s :: !errors) fmt in
  List.iter
    (fun p ->
      let n = lines p and r = rel p in
      match List.find_opt (fun (q, _, _, _) -> q = r) recorded with
      | None when n > limit -> fail "%s has %d lines (limit %d) and no recorded exception" r n limit
      | Some (_, ceiling, owner, _) when n > ceiling ->
          fail "%s has %d lines, above its recorded ceiling %d (owner %s)" r n ceiling owner
      | Some _ when n <= limit -> fail "%s is within the limit; remove its exception" r
      | _ -> ())
    files;
  List.iter
    (fun (q, _, _, _) ->
      if not (List.exists (fun p -> rel p = q) files) then fail "exception for missing file %s" q)
    recorded;
  let contents = List.map (fun p -> (rel p, In_channel.with_open_bin p In_channel.input_all)) files in
  List.iter
    (fun (r, _) ->
      if String.starts_with ~prefix:"lib/" r
         && not (String.starts_with ~prefix:"lib/model/" r)
         && Filename.check_suffix r ".ml"
      then
        let base = Filename.chop_extension (Filename.basename r) in
        let mod_name = String.capitalize_ascii base in
        let mli = Filename.chop_extension r ^ ".mli" in
        let used =
          List.exists
            (fun (other_r, text) ->
              other_r <> r && other_r <> mli && contains_module_ref text mod_name)
            contents
        in
        if not used then fail "orphaned/unreferenced library module %s (purge superseded code)" r)
    contents;
  match List.rev !errors with
  | [] -> Printf.printf "PASS: %d sources within limits; %d recorded exceptions; 0 orphan lib modules\n" (List.length files) (List.length recorded)
  | es ->
      List.iter prerr_endline es;
      exit 1
