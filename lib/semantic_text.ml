(* Pure-OCaml UTF-8 validation/truncation, HTML-aware prose cleaning, and
   fence-aware overlapping markdown chunking. *)

let normalize_ws s =
  let b = Buffer.create (String.length s) and sp = ref true in
  String.iter
    (function ' ' | '\t' | '\n' | '\r' -> if not !sp then (Buffer.add_char b ' '; sp := true) | c -> Buffer.add_char b c; sp := false)
    s;
  String.trim (Buffer.contents b)

(* Replace invalid UTF-8 byte sequences with spaces so emitted JSON is always valid UTF-8. *)
let sanitize_utf8 s =
  let n = String.length s and b = Buffer.create (String.length s) in
  let is_cont c = c land 0xc0 = 0x80 in
  let rec loop i =
    if i >= n then ()
    else
      let c0 = Char.code s.[i] in
      if c0 < 0x80 then (Buffer.add_char b s.[i]; loop (i + 1))
      else if c0 >= 0xc2 && c0 <= 0xdf && i + 1 < n && is_cont (Char.code s.[i + 1]) then
        (Buffer.add_substring b s i 2; loop (i + 2))
      else if c0 >= 0xe0 && c0 <= 0xef && i + 2 < n && is_cont (Char.code s.[i + 1]) && is_cont (Char.code s.[i + 2])
              && not (c0 = 0xe0 && Char.code s.[i + 1] < 0xa0) && not (c0 = 0xed && Char.code s.[i + 1] >= 0xa0) then
        (Buffer.add_substring b s i 3; loop (i + 3))
      else if c0 >= 0xf0 && c0 <= 0xf4 && i + 3 < n && is_cont (Char.code s.[i + 1]) && is_cont (Char.code s.[i + 2]) && is_cont (Char.code s.[i + 3])
              && not (c0 = 0xf0 && Char.code s.[i + 1] < 0x90) && not (c0 = 0xf4 && Char.code s.[i + 1] >= 0x90) then
        (Buffer.add_substring b s i 4; loop (i + 4))
      else (Buffer.add_char b ' '; loop (i + 1))
  in
  loop 0; Buffer.contents b

(* UTF-8 safe prefix truncation: never slices inside a multi-byte UTF-8 sequence. *)
let utf8_trunc n s =
  if n <= 0 then ""
  else
    let s = normalize_ws (sanitize_utf8 s) in
    let len = String.length s in
    if len <= n then s
    else
      let i = ref n in
      while !i > 0 && Char.code s.[!i] land 0xc0 = 0x80 do decr i done;
      String.sub s 0 !i

let is_html_tag s i j =
  if j <= i + 1 then false
  else
    let k = if s.[i + 1] = '/' then i + 2 else i + 1 in
    if k < j && s.[k] = '!' then true
    else
      let e = ref k in
      while !e < j && (let c = s.[!e] in (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) do incr e done;
      let tag = String.lowercase_ascii (String.sub s k (!e - k)) in
      let next_ok = !e = j || s.[!e] = ' ' || s.[!e] = '/' || s.[!e] = '\t' || s.[!e] = '\n' in
      next_ok && List.mem tag [
        "a"; "b"; "br"; "blockquote"; "code"; "details"; "div"; "em"; "h1"; "h2"; "h3"; "h4"; "h5"; "h6";
        "hr"; "i"; "img"; "kbd"; "li"; "ol"; "p"; "path"; "picture"; "pre"; "source"; "span"; "strong";
        "sub"; "summary"; "sup"; "svg"; "table"; "tbody"; "td"; "th"; "thead"; "tr"; "ul" ]

(* Strip HTML tags, markdown links/fences/formatting noise while preserving prose, generics & math. *)
let clean_prose s =
  let s = sanitize_utf8 s in
  let len = String.length s and b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    if c = '<' then (
      let j = ref (!i + 1) in
      while !j < len && s.[!j] <> '>' && !j - !i < 160 do incr j done;
      if !j < len && s.[!j] = '>' && is_html_tag s !i !j then (Buffer.add_char b ' '; i := !j + 1)
      else (Buffer.add_char b c; incr i))
    else if c = '`' then (Buffer.add_char b ' '; incr i)
    else if c = '*' || c = '~' then incr i
    else if c = '[' then (
      let j = ref (!i + 1) in
      while !j < len && s.[!j] <> ']' && !j - !i < 120 do incr j done;
      if !j + 1 < len && s.[!j] = ']' && s.[!j + 1] = '(' then (
        let k = ref (!j + 2) in
        while !k < len && s.[!k] <> ')' && !k - !j < 240 do incr k done;
        if !k < len && s.[!k] = ')' then (Buffer.add_substring b s (!i + 1) (!j - !i - 1); i := !k + 1)
        else (Buffer.add_char b c; incr i))
      else (Buffer.add_char b c; incr i))
    else (Buffer.add_char b c; incr i)
  done;
  normalize_ws (Buffer.contents b)

let split_long_chunks ~max_c ~overlap body =
  let body = sanitize_utf8 body and max_c = max 16 max_c and overlap = max 0 overlap in
  let n = String.length body in
  if n <= max_c then [ body ]
  else
    let rec go acc pos =
      if pos >= n then List.rev acc
      else
        let target = min n (pos + max_c) in
        let cut =
          if target >= n then n
          else
            let i = ref target in
            while !i > pos + (max_c / 2) && body.[!i - 1] <> '\n' && body.[!i - 1] <> ' ' do decr i done;
            let k = ref (if !i > pos + (max_c / 2) then !i else target) in
            while !k > pos && Char.code body.[!k] land 0xc0 = 0x80 do decr k done;
            if !k > pos then !k
            else (let f = ref (pos + 1) in while !f < n && Char.code body.[!f] land 0xc0 = 0x80 do incr f done; !f)
        in
        let piece = String.trim (String.sub body pos (cut - pos)) in
        let acc = if String.length piece >= 30 then piece :: acc else acc in
        if cut >= n then List.rev acc
        else
          let j = ref (max (pos + 1) (cut - overlap)) in
          while !j < n && Char.code body.[!j] land 0xc0 = 0x80 do incr j done;
          go acc !j
    in go [] 0

let fence_marker t =
  let n = String.length t in
  if n >= 3 && (t.[0] = '`' || t.[0] = '~') then
    let ch = t.[0] and i = ref 0 in
    while !i < n && t.[!i] = ch do incr i done;
    if !i >= 3 then Some (ch, !i, String.trim (String.sub t !i (n - !i))) else None
  else None

let is_atx_heading t =
  let n = String.length t and i = ref 0 in
  while !i < n && !i < 6 && t.[!i] = '#' do incr i done;
  !i >= 1 && (!i = n || t.[!i] = ' ' || t.[!i] = '\t')

let split_markdown_chunks ~base_key ~max_c ~overlap raw =
  let sections = ref [] and cur_title = ref base_key and cur_buf = Buffer.create 256 and idx = ref 0 and fence = ref None in
  let flush () =
    let body = String.trim (Buffer.contents cur_buf) in
    Buffer.clear cur_buf;
    if String.length (clean_prose body) >= 35 then
      List.iter (fun chunk -> incr idx; sections := (Printf.sprintf "%s#%d" base_key !idx, !cur_title, chunk) :: !sections)
        (split_long_chunks ~max_c ~overlap body)
  in
  List.iter (fun l ->
    let t = String.trim l in
    match (!fence, fence_marker t) with
    | None, Some (ch, flen, _) -> fence := Some (ch, flen); Buffer.add_string cur_buf l; Buffer.add_char cur_buf '\n'
    | Some (ch, flen), Some (c2, l2, rest) when c2 = ch && l2 >= flen && rest = "" ->
        fence := None; Buffer.add_string cur_buf l; Buffer.add_char cur_buf '\n'
    | None, _ when is_atx_heading t ->
        flush ();
        let h = clean_prose (String.map (function '#' -> ' ' | c -> c) t) in
        cur_title := if h = "" then base_key else base_key ^ " — " ^ h
    | _ -> Buffer.add_string cur_buf l; Buffer.add_char cur_buf '\n') (String.split_on_char '\n' (sanitize_utf8 raw));
  flush (); List.rev !sections
