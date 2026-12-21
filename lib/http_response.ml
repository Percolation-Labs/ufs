(* URL decoding, query parameters and HTTP JSON response builders. *)

open Http_types
open Http_json

let hex_val c =
  match c with
  | '0' .. '9' -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' -> Some (10 + Char.code c - Char.code 'a')
  | 'A' .. 'F' -> Some (10 + Char.code c - Char.code 'A')
  | _ -> None

let url_decode ~plus_as_space s =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    if plus_as_space && c = '+' then (
      Buffer.add_char buf ' ';
      incr i)
    else if c = '%' && !i + 2 < len then
      match (hex_val s.[!i + 1], hex_val s.[!i + 2]) with
      | Some hi, Some lo ->
          Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
          i := !i + 3
      | _ ->
          Buffer.add_char buf c;
          incr i
    else (
      Buffer.add_char buf c;
      incr i)
  done;
  Buffer.contents buf

let parse_query qs =
  if qs = "" then []
  else
    String.split_on_char '&' qs
    |> List.filter_map (fun part ->
           if part = "" then None
           else
             match String.index_opt part '=' with
             | None -> Some (url_decode ~plus_as_space:true part, "")
             | Some idx ->
                 let k = String.sub part 0 idx in
                 let v = String.sub part (idx + 1) (String.length part - idx - 1) in
                 Some
                   ( url_decode ~plus_as_space:true k,
                     url_decode ~plus_as_space:true v ))

let json_response ?(status = 200) ?(reason = "OK") j =
  {
    status;
    reason;
    content_type = "application/json; charset=utf-8";
    body = json_to_string j;
  }

let bad_request msg =
  json_response ~status:400 ~reason:"Bad Request"
    (JObject [ ("error", JString msg) ])

let method_not_allowed () =
  json_response ~status:405 ~reason:"Method Not Allowed"
    (JObject [ ("error", JString "method not allowed") ])

let not_found () =
  json_response ~status:404 ~reason:"Not Found"
    (JObject [ ("error", JString "not found") ])

let query_nonempty query name =
  match List.assoc_opt name query with
  | Some v when v <> "" -> Some v
  | _ -> None

let query_int64_opt query name =
  match query_nonempty query name with
  | None -> Ok None
  | Some raw -> (
      match Int64.of_string_opt raw with
      | Some n -> Ok (Some n)
      | None -> Error (Printf.sprintf "query parameter '%s' must be an int64" name))

let query_int_opt query name =
  match query_nonempty query name with
  | None -> Ok None
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n >= 0 -> Ok (Some n)
      | _ ->
          Error
            (Printf.sprintf "query parameter '%s' must be a non-negative integer" name))
