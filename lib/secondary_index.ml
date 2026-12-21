(* In-memory secondary field index over committed Recollect frames.
   Pure OCaml 5.5 stdlib-only implementation (zero external dependencies). *)

type bucket = (string, Frame.t) Hashtbl.t
type field_index = (string, bucket) Hashtbl.t

type t = {
  fields : string list;
  field_set : (string, unit) Hashtbl.t;
  inverted : (string, field_index) Hashtbl.t;
  by_entity_type : field_index;
  by_kind : field_index;
  entity_fields : (string, (string * string) list) Hashtbl.t;
  live_frames : (string, Frame.t) Hashtbl.t;
  latest_seen : (string, int64 * int64) Hashtbl.t;
  lsn_to_key : (string * int64, string) Hashtbl.t;
}

let default_fields = [ "status"; "verdict"; "op"; "owner"; "priority" ]

(* ------------------------------------------------------------------------- *)
(* Compact RFC 8259 top-level JSON object scalar extractor                   *)
(* ------------------------------------------------------------------------- *)

module Json_extract = struct
  exception Abort

  type state = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let max_depth = 128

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

  let hex_digit = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (10 + Char.code c - Char.code 'a')
    | 'A' .. 'F' as c -> Some (10 + Char.code c - Char.code 'A')
    | _ -> None

  let read_hex4 st =
    if st.pos + 4 > st.len then raise Abort;
    let acc = ref 0 in
    for i = 0 to 3 do
      match hex_digit st.src.[st.pos + i] with
      | Some d -> acc := (!acc lsl 4) lor d
      | None -> raise Abort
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
    if st.pos >= st.len || st.src.[st.pos] <> '"' then raise Abort;
    st.pos <- st.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if st.pos >= st.len then raise Abort;
      let c = st.src.[st.pos] in
      st.pos <- st.pos + 1;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if st.pos >= st.len then raise Abort;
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
                  else raise Abort)
                else raise Abort)
              else if hi >= 0xDC00 && hi <= 0xDFFF then raise Abort
              else add_utf8_codepoint buf hi
          | _ -> raise Abort);
          loop ()
      | _ when Char.code c < 0x20 -> raise Abort
      | _ ->
          Buffer.add_char buf c;
          loop ()
    in
    loop ()

  let expect_literal st lit =
    let n = String.length lit in
    if st.pos + n <= st.len && String.sub st.src st.pos n = lit then
      st.pos <- st.pos + n
    else raise Abort

  let is_digit = function '0' .. '9' -> true | _ -> false

  (* Parse a JSON number; returns Some canonical_int_string for integers, None for floats. *)
  let parse_number st =
    let start = st.pos in
    if st.pos < st.len && st.src.[st.pos] = '-' then st.pos <- st.pos + 1;
    if st.pos >= st.len then raise Abort;
    (match st.src.[st.pos] with
    | '0' -> st.pos <- st.pos + 1
    | '1' .. '9' ->
        while st.pos < st.len && is_digit st.src.[st.pos] do
          st.pos <- st.pos + 1
        done
    | _ -> raise Abort);
    let is_float = ref false in
    if st.pos < st.len && st.src.[st.pos] = '.' then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then raise Abort;
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    if st.pos < st.len && (st.src.[st.pos] = 'e' || st.src.[st.pos] = 'E') then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos < st.len && (st.src.[st.pos] = '+' || st.src.[st.pos] = '-') then
        st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then raise Abort;
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    if !is_float then None
    else
      let raw = String.sub st.src start (st.pos - start) in
      match Int64.of_string_opt raw with
      | Some n -> Some (Int64.to_string n)
      | None -> Some raw

  let rec skip_value st depth =
    if depth > max_depth then raise Abort;
    skip_ws st;
    if st.pos >= st.len then raise Abort;
    match st.src.[st.pos] with
    | '"' -> ignore (parse_string st)
    | 't' -> expect_literal st "true"
    | 'f' -> expect_literal st "false"
    | 'n' -> expect_literal st "null"
    | '-' | '0' .. '9' -> ignore (parse_number st)
    | '[' ->
        st.pos <- st.pos + 1;
        skip_ws st;
        if st.pos < st.len && st.src.[st.pos] = ']' then st.pos <- st.pos + 1
        else
          let rec loop () =
            skip_value st (depth + 1);
            skip_ws st;
            if st.pos >= st.len then raise Abort;
            match st.src.[st.pos] with
            | ',' ->
                st.pos <- st.pos + 1;
                loop ()
            | ']' -> st.pos <- st.pos + 1
            | _ -> raise Abort
          in
          loop ()
    | '{' ->
        st.pos <- st.pos + 1;
        skip_ws st;
        if st.pos < st.len && st.src.[st.pos] = '}' then st.pos <- st.pos + 1
        else
          let rec loop () =
            skip_ws st;
            ignore (parse_string st);
            skip_ws st;
            if st.pos >= st.len || st.src.[st.pos] <> ':' then raise Abort;
            st.pos <- st.pos + 1;
            skip_value st (depth + 1);
            skip_ws st;
            if st.pos >= st.len then raise Abort;
            match st.src.[st.pos] with
            | ',' ->
                st.pos <- st.pos + 1;
                loop ()
            | '}' -> st.pos <- st.pos + 1
            | _ -> raise Abort
          in
          loop ()
    | _ -> raise Abort

  let parse_top_level_scalar st =
    skip_ws st;
    if st.pos >= st.len then raise Abort;
    match st.src.[st.pos] with
    | '"' -> Some (parse_string st)
    | 't' ->
        expect_literal st "true";
        Some "true"
    | 'f' ->
        expect_literal st "false";
        Some "false"
    | 'n' ->
        expect_literal st "null";
        None
    | '-' | '0' .. '9' -> parse_number st
    | '[' | '{' ->
        skip_value st 1;
        None
    | _ -> raise Abort

  let extract_object (src : string) : (string * string) list option =
    let st = { src; len = String.length src; pos = 0 } in
    try
      skip_ws st;
      if st.pos >= st.len || st.src.[st.pos] <> '{' then None
      else (
        st.pos <- st.pos + 1;
        skip_ws st;
        let tbl : (string, string option) Hashtbl.t = Hashtbl.create 16 in
        let order = ref [] in
        let record k v_opt =
          if not (Hashtbl.mem tbl k) then order := k :: !order;
          Hashtbl.replace tbl k v_opt
        in
        (if st.pos < st.len && st.src.[st.pos] = '}' then st.pos <- st.pos + 1
        else
          let rec loop () =
            skip_ws st;
            let k = parse_string st in
            skip_ws st;
            if st.pos >= st.len || st.src.[st.pos] <> ':' then raise Abort;
            st.pos <- st.pos + 1;
            let v_opt = parse_top_level_scalar st in
            record k v_opt;
            skip_ws st;
            if st.pos >= st.len then raise Abort;
            match st.src.[st.pos] with
            | ',' ->
                st.pos <- st.pos + 1;
                loop ()
            | '}' -> st.pos <- st.pos + 1
            | _ -> raise Abort
          in
          loop ());
        skip_ws st;
        if st.pos <> st.len then None
        else
          let pairs =
            List.rev !order
            |> List.filter_map (fun k ->
                   match Hashtbl.find_opt tbl k with
                   | Some (Some v) -> Some (k, v)
                   | _ -> None)
          in
          Some pairs)
    with Abort -> None
end

(* ------------------------------------------------------------------------- *)
(* Semicolon-delimited k=v;k2=v2 payload extractor                           *)
(* ------------------------------------------------------------------------- *)

let extract_kv_pairs (payload : string) : (string * string) list =
  let tbl : (string, string option) Hashtbl.t = Hashtbl.create 8 in
  let order = ref [] in
  let record k v_opt =
    if not (Hashtbl.mem tbl k) then order := k :: !order;
    Hashtbl.replace tbl k v_opt
  in
  let parts = String.split_on_char ';' payload in
  List.iter
    (fun seg ->
      match String.index_opt seg '=' with
      | None -> ()
      | Some eq ->
          let k = String.trim (String.sub seg 0 eq) in
          if k <> "" then
            let v =
              String.trim
                (String.sub seg (eq + 1) (String.length seg - eq - 1))
            in
            if v = "" then record k None else record k (Some v))
    parts;
  List.rev !order
  |> List.filter_map (fun k ->
         match Hashtbl.find_opt tbl k with
         | Some (Some v) -> Some (k, v)
         | _ -> None)

let extract_payload_fields (payload : string) : (string * string) list =
  match Json_extract.extract_object payload with
  | Some pairs -> pairs
  | None -> extract_kv_pairs payload

(* ------------------------------------------------------------------------- *)
(* Inverted index helpers                                                    *)
(* ------------------------------------------------------------------------- *)

let normalize_fields (fields : string list) : string list =
  let seen = Hashtbl.create (List.length fields) in
  List.filter_map
    (fun raw ->
      let f = String.trim raw in
      if f = "" || Hashtbl.mem seen f then None
      else (
        Hashtbl.replace seen f ();
        Some f))
    fields

let add_to_field_index (fidx : field_index) (value : string) (ck : string)
    (frame : Frame.t) : unit =
  let bucket =
    match Hashtbl.find_opt fidx value with
    | Some b -> b
    | None ->
        let b = Hashtbl.create 8 in
        Hashtbl.replace fidx value b;
        b
  in
  Hashtbl.replace bucket ck frame

let remove_from_field_index (fidx : field_index) (value : string) (ck : string)
    : unit =
  match Hashtbl.find_opt fidx value with
  | None -> ()
  | Some bucket ->
      Hashtbl.remove bucket ck;
      if Hashtbl.length bucket = 0 then Hashtbl.remove fidx value

let remove_entity (t : t) (ck : string) : unit =
  (match Hashtbl.find_opt t.entity_fields ck with
  | None -> ()
  | Some entries ->
      List.iter
        (fun (field, value) ->
          match Hashtbl.find_opt t.inverted field with
          | None -> ()
          | Some fidx -> remove_from_field_index fidx value ck)
        entries;
      Hashtbl.remove t.entity_fields ck);
  match Hashtbl.find_opt t.live_frames ck with
  | None -> ()
  | Some prev ->
      remove_from_field_index t.by_entity_type prev.entity_type ck;
      remove_from_field_index t.by_kind "live" ck;
      (match Hashtbl.find_opt t.lsn_to_key (prev.stream, prev.lsn) with
      | Some mapped_ck when mapped_ck = ck ->
          Hashtbl.remove t.lsn_to_key (prev.stream, prev.lsn)
      | _ -> ());
      Hashtbl.remove t.live_frames ck

let compare_version (e1, l1) (e2, l2) =
  match Int64.compare e1 e2 with
  | 0 -> Int64.compare l1 l2
  | c -> c

let should_apply (t : t) (ck : string) (frame : Frame.t) : bool =
  let ver = (frame.epoch, frame.lsn) in
  match Hashtbl.find_opt t.latest_seen ck with
  | None ->
      Hashtbl.replace t.latest_seen ck ver;
      true
  | Some prev_ver ->
      if compare_version ver prev_ver >= 0 then (
        Hashtbl.replace t.latest_seen ck ver;
        true)
      else false

(* ------------------------------------------------------------------------- *)
(* Public API                                                                *)
(* ------------------------------------------------------------------------- *)

let create ?(fields = default_fields) () : t =
  let fields = normalize_fields fields in
  let field_set = Hashtbl.create (max 8 (List.length fields)) in
  let inverted = Hashtbl.create (max 8 (List.length fields)) in
  List.iter
    (fun f ->
      Hashtbl.replace field_set f ();
      Hashtbl.replace inverted f (Hashtbl.create 16))
    fields;
  {
    fields;
    field_set;
    inverted;
    by_entity_type = Hashtbl.create 16;
    by_kind = Hashtbl.create 4;
    entity_fields = Hashtbl.create 64;
    live_frames = Hashtbl.create 64;
    latest_seen = Hashtbl.create 64;
    lsn_to_key = Hashtbl.create 64;
  }

let index_frame (t : t) (frame : Frame.t) : unit =
  let ck =
    Frame.composite_key ~stream:frame.stream ~entity_type:frame.entity_type
      ~key:frame.key
  in
  match frame.kind with
  | Frame.Live ->
      if should_apply t ck frame then (
        remove_entity t ck;
        let extracted = extract_payload_fields frame.payload in
        let seen_configured = Hashtbl.create 8 in
        let recorded = ref [] in
        List.iter
          (fun (field, value) ->
            if Hashtbl.mem t.field_set field then (
              Hashtbl.replace seen_configured field ();
              (match Hashtbl.find_opt t.inverted field with
              | Some fidx -> add_to_field_index fidx value ck frame
              | None -> ());
              recorded := (field, value) :: !recorded))
          extracted;
        if
          Hashtbl.mem t.field_set "entity_type"
          && not (Hashtbl.mem seen_configured "entity_type")
        then (
          (match Hashtbl.find_opt t.inverted "entity_type" with
          | Some fidx -> add_to_field_index fidx frame.entity_type ck frame
          | None -> ());
          recorded := ("entity_type", frame.entity_type) :: !recorded);
        if
          Hashtbl.mem t.field_set "kind"
          && not (Hashtbl.mem seen_configured "kind")
        then (
          (match Hashtbl.find_opt t.inverted "kind" with
          | Some fidx -> add_to_field_index fidx "live" ck frame
          | None -> ());
          recorded := ("kind", "live") :: !recorded);
        if !recorded <> [] then Hashtbl.replace t.entity_fields ck !recorded;
        Hashtbl.replace t.live_frames ck frame;
        Hashtbl.replace t.lsn_to_key (frame.stream, frame.lsn) ck;
        add_to_field_index t.by_entity_type frame.entity_type ck frame;
        add_to_field_index t.by_kind "live" ck frame)
  | Frame.Tombstone | Frame.Omitted _ ->
      if should_apply t ck frame then remove_entity t ck
  | Frame.Retract target_lsn -> (
      match Hashtbl.find_opt t.lsn_to_key (frame.stream, target_lsn) with
      | None -> ()
      | Some target_ck -> (
          match Hashtbl.find_opt t.live_frames target_ck with
          | Some live when live.lsn = target_lsn ->
              ignore (should_apply t target_ck frame);
              remove_entity t target_ck
          | _ -> ()))

let compare_frame_order (a : Frame.t) (b : Frame.t) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match Int64.compare a.epoch b.epoch with
      | 0 -> Int64.compare a.lsn b.lsn
      | c -> c)
  | c -> c

let rebuild ?fields (frames : Frame.t list) : t =
  let t = create ?fields () in
  let ordered = List.stable_sort compare_frame_order frames in
  List.iter (index_frame t) ordered;
  t

let compare_result_frames (a : Frame.t) (b : Frame.t) : int =
  match String.compare a.entity_type b.entity_type with
  | 0 -> (
      match String.compare a.key b.key with
      | 0 -> compare_frame_order a b
      | c -> c)
  | c -> c

let take (limit : int) (lst : 'a list) : 'a list =
  if limit <= 0 then []
  else
    let rec loop n acc = function
      | [] -> List.rev acc
      | _ when n <= 0 -> List.rev acc
      | x :: xs -> loop (n - 1) (x :: acc) xs
    in
    loop limit [] lst

let query ?entity_type ~field ~value ?(limit = 100) (t : t) : Frame.t list =
  if limit <= 0 then []
  else
    let fidx_opt =
      match Hashtbl.find_opt t.inverted field with
      | Some fidx -> Some fidx
      | None ->
          if field = "entity_type" then Some t.by_entity_type
          else if field = "kind" then Some t.by_kind
          else None
    in
    match fidx_opt with
    | None -> []
    | Some fidx -> (
        match Hashtbl.find_opt fidx value with
        | None -> []
        | Some bucket ->
            let matches =
              Hashtbl.fold
                (fun _ck (frame : Frame.t) acc ->
                  match entity_type with
                  | Some et when frame.entity_type <> et -> acc
                  | _ -> frame :: acc)
                bucket []
            in
            matches |> List.sort compare_result_frames |> take limit)

let indexed_fields (t : t) : string list = t.fields

let stats (t : t) : (string * int) list =
  List.map
    (fun field ->
      let count =
        match Hashtbl.find_opt t.inverted field with
        | None -> 0
        | Some fidx ->
            Hashtbl.fold
              (fun _value bucket acc -> acc + Hashtbl.length bucket)
              fidx 0
      in
      (field, count))
    t.fields
