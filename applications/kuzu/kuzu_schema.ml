(* Infer typed KuzuDB columns [p_*] from top-level scalar JSON payload fields
   so downstream Cypher queries can filter, aggregate, and rank natively without
   manual JSON parsing. *)

open Recollect
open Http_json

type col_type = Str | Int64 | Bool
type col_spec = { raw_key : string; col_name : string; typ : col_type }

let sanitize_ident raw =
  let s = String.lowercase_ascii (String.trim raw) in
  let buf = Buffer.create (String.length s + 4) in
  String.iter
    (fun c ->
      match c with
      | 'a' .. 'z' | '0' .. '9' | '_' -> Buffer.add_char buf c
      | _ -> Buffer.add_char buf '_')
    s;
  let out = Buffer.contents buf in
  if out = "" then "entity"
  else match out.[0] with 'a' .. 'z' | '_' -> out | _ -> "t_" ^ out

let kuzu_type_name = function Str -> "STRING" | Int64 -> "INT64" | Bool -> "BOOL"

let parse_payload_fields payload =
  match Json_parser.parse payload with
  | Ok (JObject fs) -> fs
  | _ -> []

let scalar_type_opt = function
  | JInt _ -> Some Int64
  | JBool _ -> Some Bool
  | JString _ -> Some Str
  | JFloat _ -> Some Str
  | JNull | JArray _ | JObject _ -> None

let merge_type a b = if a = b then a else Str

let infer_columns (rows : Reconstruct.rel_row list) : col_spec list =
  let tbl : (string, col_type) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      List.iter
        (fun (k, v) ->
          match scalar_type_opt v with
          | None -> ()
          | Some t -> (
              match Hashtbl.find_opt tbl k with
              | None -> Hashtbl.replace tbl k t
              | Some prev -> Hashtbl.replace tbl k (merge_type prev t)))
        (parse_payload_fields r.payload))
    rows;
  let seen_names = Hashtbl.create 8 in
  Hashtbl.fold (fun raw_key typ acc -> (raw_key, typ) :: acc) tbl []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  |> List.filter_map (fun (raw_key, typ) ->
         let col_name = "p_" ^ sanitize_ident raw_key in
         if Hashtbl.mem seen_names col_name then None
         else (
           Hashtbl.replace seen_names col_name ();
           Some { raw_key; col_name; typ }))

let extract_value spec fields =
  match List.assoc_opt spec.raw_key fields with
  | None | Some JNull -> ""
  | Some (JInt n) -> Int64.to_string n
  | Some (JBool b) -> if b then "true" else "false"
  | Some (JString s) -> s
  | Some (JFloat f) -> Printf.sprintf "%g" f
  | Some other -> json_to_string other
