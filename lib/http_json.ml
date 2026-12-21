(* Compact, standards-compliant recursive-descent JSON parser and emitter. *)

type json =
  | JNull
  | JBool of bool
  | JInt of int64
  | JFloat of float
  | JString of string
  | JArray of json list
  | JObject of (string * json) list

let json_escape_into buf s =
  Buffer.add_char buf '"';
  let len = String.length s in
  for i = 0 to len - 1 do
    match s.[i] with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | c when Char.code c < 0x20 ->
        Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  done;
  Buffer.add_char buf '"'

let rec write_json buf = function
  | JNull -> Buffer.add_string buf "null"
  | JBool true -> Buffer.add_string buf "true"
  | JBool false -> Buffer.add_string buf "false"
  | JInt n -> Buffer.add_string buf (Int64.to_string n)
  | JFloat f ->
      if Float.is_nan f || Float.is_infinite f then Buffer.add_string buf "null"
      else
        let s = Printf.sprintf "%.15g" f in
        Buffer.add_string buf s
  | JString s -> json_escape_into buf s
  | JArray items ->
      Buffer.add_char buf '[';
      List.iteri
        (fun idx item ->
          if idx > 0 then Buffer.add_char buf ',';
          write_json buf item)
        items;
      Buffer.add_char buf ']'
  | JObject pairs ->
      Buffer.add_char buf '{';
      List.iteri
        (fun idx (k, v) ->
          if idx > 0 then Buffer.add_char buf ',';
          json_escape_into buf k;
          Buffer.add_char buf ':';
          write_json buf v)
        pairs;
      Buffer.add_char buf '}'

let json_to_string j =
  let buf = Buffer.create 256 in
  write_json buf j;
  Buffer.contents buf

module Json_parser = struct
  exception Parse_error of string

  type state = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let fail st msg =
    raise (Parse_error (Printf.sprintf "JSON parse error at offset %d: %s" st.pos msg))

  let skip_ws st =
    while
      st.pos < st.len
      &&
      match st.src.[st.pos] with
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    do
      st.pos <- st.pos + 1
    done

  let hex_digit c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (10 + Char.code c - Char.code 'a')
    | 'A' .. 'F' -> Some (10 + Char.code c - Char.code 'A')
    | _ -> None

  let read_hex4 st =
    if st.pos + 4 > st.len then fail st "incomplete \\uXXXX escape";
    let acc = ref 0 in
    for i = 0 to 3 do
      match hex_digit st.src.[st.pos + i] with
      | Some d -> acc := (!acc lsl 4) lor d
      | None -> fail st "invalid hex digit in \\uXXXX escape"
    done;
    st.pos <- st.pos + 4;
    !acc

  let add_utf8_codepoint buf cp =
    if cp <= 0x7F then Buffer.add_char buf (Char.chr cp)
    else if cp <= 0x7FF then (
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp <= 0xFFFF then (
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))

  let parse_string st =
    if st.pos >= st.len || st.src.[st.pos] <> '"' then fail st "expected '\"'";
    st.pos <- st.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if st.pos >= st.len then fail st "unterminated string";
      let c = st.src.[st.pos] in
      st.pos <- st.pos + 1;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if st.pos >= st.len then fail st "unterminated escape";
          let esc = st.src.[st.pos] in
          st.pos <- st.pos + 1;
          (match esc with
          | '"' -> Buffer.add_char buf '"'
          | '\\' -> Buffer.add_char buf '\\'
          | '/' -> Buffer.add_char buf '/'
          | 'b' -> Buffer.add_char buf '\b'
          | 'f' -> Buffer.add_char buf '\012'
          | 'n' -> Buffer.add_char buf '\n'
          | 'r' -> Buffer.add_char buf '\r'
          | 't' -> Buffer.add_char buf '\t'
          | 'u' ->
              let hi = read_hex4 st in
              if hi >= 0xD800 && hi <= 0xDBFF then (
                if
                  st.pos + 2 <= st.len
                  && st.src.[st.pos] = '\\'
                  && st.src.[st.pos + 1] = 'u'
                then (
                  st.pos <- st.pos + 2;
                  let lo = read_hex4 st in
                  if lo >= 0xDC00 && lo <= 0xDFFF then
                    let cp =
                      0x10000 + (((hi - 0xD800) lsl 10) lor (lo - 0xDC00))
                    in
                    add_utf8_codepoint buf cp
                  else fail st "invalid low surrogate in unicode escape")
                else fail st "missing low surrogate after high surrogate")
              else if hi >= 0xDC00 && hi <= 0xDFFF then
                fail st "unexpected unpaired low surrogate"
              else add_utf8_codepoint buf hi
          | _ -> fail st "invalid escape sequence");
          loop ()
      | _ when Char.code c < 0x20 -> fail st "unescaped control character in string"
      | _ ->
          Buffer.add_char buf c;
          loop ()
    in
    loop ()

  let expect_literal st lit value =
    let n = String.length lit in
    if st.pos + n <= st.len && String.sub st.src st.pos n = lit then (
      st.pos <- st.pos + n;
      value)
    else fail st ("expected " ^ lit)

  let is_digit = function '0' .. '9' -> true | _ -> false

  let parse_number st =
    let start = st.pos in
    if st.pos < st.len && st.src.[st.pos] = '-' then st.pos <- st.pos + 1;
    if st.pos >= st.len then fail st "expected digit";
    (match st.src.[st.pos] with
    | '0' -> st.pos <- st.pos + 1
    | '1' .. '9' ->
        while st.pos < st.len && is_digit st.src.[st.pos] do
          st.pos <- st.pos + 1
        done
    | _ -> fail st "invalid number");
    let is_float = ref false in
    if st.pos < st.len && st.src.[st.pos] = '.' then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
        fail st "expected digit after decimal point";
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    if st.pos < st.len && (st.src.[st.pos] = 'e' || st.src.[st.pos] = 'E') then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos < st.len && (st.src.[st.pos] = '+' || st.src.[st.pos] = '-') then
        st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
        fail st "expected digit in exponent";
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    let raw = String.sub st.src start (st.pos - start) in
    if not !is_float then
      match Int64.of_string_opt raw with
      | Some n -> JInt n
      | None -> (
          match Float.of_string_opt raw with
          | Some f -> JFloat f
          | None -> fail st "number out of range")
    else
      match Float.of_string_opt raw with
      | Some f -> JFloat f
      | None -> fail st "invalid floating-point number"

  let rec parse_value st =
    skip_ws st;
    if st.pos >= st.len then fail st "unexpected end of input";
    match st.src.[st.pos] with
    | 'n' -> expect_literal st "null" JNull
    | 't' -> expect_literal st "true" (JBool true)
    | 'f' -> expect_literal st "false" (JBool false)
    | '"' -> JString (parse_string st)
    | '[' -> parse_array st
    | '{' -> parse_object st
    | '-' | '0' .. '9' -> parse_number st
    | _ -> fail st "unexpected character"

  and parse_array st =
    st.pos <- st.pos + 1;
    skip_ws st;
    if st.pos < st.len && st.src.[st.pos] = ']' then (
      st.pos <- st.pos + 1;
      JArray [])
    else
      let rec loop acc =
        let v = parse_value st in
        skip_ws st;
        if st.pos >= st.len then fail st "unterminated array";
        match st.src.[st.pos] with
        | ',' ->
            st.pos <- st.pos + 1;
            loop (v :: acc)
        | ']' ->
            st.pos <- st.pos + 1;
            JArray (List.rev (v :: acc))
        | _ -> fail st "expected ',' or ']' in array"
      in
      loop []

  and parse_object st =
    st.pos <- st.pos + 1;
    skip_ws st;
    if st.pos < st.len && st.src.[st.pos] = '}' then (
      st.pos <- st.pos + 1;
      JObject [])
    else
      let rec loop acc =
        skip_ws st;
        let k = parse_string st in
        skip_ws st;
        if st.pos >= st.len || st.src.[st.pos] <> ':' then
          fail st "expected ':' after object key";
        st.pos <- st.pos + 1;
        let v = parse_value st in
        skip_ws st;
        if st.pos >= st.len then fail st "unterminated object";
        match st.src.[st.pos] with
        | ',' ->
            st.pos <- st.pos + 1;
            loop ((k, v) :: acc)
        | '}' ->
            st.pos <- st.pos + 1;
            JObject (List.rev ((k, v) :: acc))
        | _ -> fail st "expected ',' or '}' in object"
      in
      loop []

  let parse src =
    let st = { src; len = String.length src; pos = 0 } in
    try
      let v = parse_value st in
      skip_ws st;
      if st.pos <> st.len then
        Error (Printf.sprintf "JSON parse error at offset %d: trailing characters" st.pos)
      else Ok v
    with Parse_error msg -> Error msg
end
