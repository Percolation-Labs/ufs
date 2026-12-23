(* Derived off-Raft vector predicate index backed by Vector_codec quantization
   and a compact CRC32C-verified binary sidecar file (vectors.rcl). *)

open Vector_codec

type entry_input = {
  stream : string; entity_type : string; key : string;
  rev : int64; lsn : int64; field : string; vector : float array;
}

type space_stats = {
  model_id : string; dims : int; entry_count : int;
  indexed_up_to_lsn : int64; binary_bytes_per_vec : int;
}

type scored_row = {
  row : Reconstruct.rel_row; score : float; hamming : int; matched_field : string;
}

type search_result = {
  model_id : string; dims : int; indexed_up_to_lsn : int64;
  unindexed_tail_count : int; candidates_scored : int; hits : scored_row list;
}

type row_id = string * string * string * int64 * int64

type space = {
  model_id : string; dims : int; pad_dims : int;
  signs : float array;
  entries : (row_id, (string * encoded_vec) list) Hashtbl.t;
  mutable entry_count : int;
  mutable indexed_up_to_lsn : int64;
}

type t = { path : string option; mu : Mutex.t; spaces : (string, space) Hashtbl.t }

let get_or_create_space t ~model_id ~dims : (space * bool, string) result =
  if not (valid_token model_id) then Error "invalid model_id"
  else if dims <= 0 || dims > 16384 then Error "dims must be in 1..16384"
  else
    match Hashtbl.find_opt t.spaces model_id with
    | Some sp ->
        if sp.dims <> dims then
          Error (Printf.sprintf "model '%s' expects dims=%d, got %d" model_id sp.dims dims)
        else Ok (sp, false)
    | None ->
        let pad_dims = next_pow2 dims in
        let sp = { model_id; dims; pad_dims; signs = deterministic_signs ~model_id ~pad_dims;
                   entries = Hashtbl.create 64; entry_count = 0; indexed_up_to_lsn = 0L } in
        Hashtbl.replace t.spaces model_id sp;
        Ok (sp, true)

let put_encoded sp (id : row_id) field enc =
  let prev = Option.value (Hashtbl.find_opt sp.entries id) ~default:[] in
  let existed = List.exists (fun (f, _) -> f = field) prev in
  let next = (field, enc) :: List.filter (fun (f, _) -> f <> field) prev in
  Hashtbl.replace sp.entries id next;
  if not existed then sp.entry_count <- sp.entry_count + 1

let space_to_stats sp : space_stats =
  { model_id = sp.model_id; dims = sp.dims; entry_count = sp.entry_count;
    indexed_up_to_lsn = sp.indexed_up_to_lsn; binary_bytes_per_vec = ((sp.pad_dims + 63) / 64) * 8 }

let append_frames path frames =
  if frames <> [] then
    let oc = open_out_gen [ Open_creat; Open_append; Open_binary ] 0o644 path in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
        List.iter (output_string oc) frames;
        flush oc)

let apply_record t = function
  | Cursor { model_id; dims; lsn } -> (
      match get_or_create_space t ~model_id ~dims with
      | Ok (sp, _) when lsn > sp.indexed_up_to_lsn -> sp.indexed_up_to_lsn <- lsn | _ -> ())
  | Entry { model_id; dims; stream; entity_type; key; rev; lsn; field; enc } -> (
      match get_or_create_space t ~model_id ~dims with
      | Ok (sp, _) ->
          put_encoded sp (stream, entity_type, key, rev, lsn) field enc;
          if lsn > sp.indexed_up_to_lsn then sp.indexed_up_to_lsn <- lsn
      | Error _ -> ())

let is_hex_byte b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102) || (b >= 65 && b <= 70)

let read_binary_record ic pos file_len =
  if file_len - pos < 13 then None
  else
    match really_input_string ic 7 with
    | exception End_of_file -> None
    | hdr when hdr.[0] = bin_magic.[1] && hdr.[1] = bin_magic.[2] && hdr.[2] = bin_magic.[3] -> (
        match Int32.unsigned_to_int (String.get_int32_be hdr 3) with
        | Some plen when plen >= 1 && plen <= max_frame_payload && plen + 4 <= file_len - pos_in ic -> (
            match let p = really_input_string ic plen in let c = really_input_string ic 4 in (p, c) with
            | exception End_of_file -> None
            | p, c when String.get_int32_be c 0 = Crc.crc32c p -> decode_binary_payload p
            | _ -> None)
        | _ -> None)
    | _ -> None

let replay_sidecar t path =
  if Sys.file_exists path then
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        let file_len = in_channel_length ic in
        let rec loop () =
          let pos = pos_in ic in
          if pos < file_len then
            match input_byte ic with
            | exception End_of_file -> ()
            | b0 when b0 = Char.code bin_magic.[0] -> (
                match read_binary_record ic pos file_len with
                | Some r -> apply_record t r; loop () | None -> ())
            | b0 when is_hex_byte b0 -> (
                seek_in ic pos;
                match input_line ic with
                | exception End_of_file -> ()
                | line -> Option.iter (apply_record t) (decode_line line); loop ())
            | _ -> ()
        in
        loop ())

let create ?path () =
  let t = { path; mu = Mutex.create (); spaces = Hashtbl.create 8 } in
  Option.iter (replay_sidecar t) path;
  t

let with_lock t f =
  Mutex.lock t.mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) f

let upsert_batch t ~model_id ~dims ?indexed_up_to_lsn entries =
  with_lock t (fun () ->
      match indexed_up_to_lsn with
      | Some c when c < 0L -> Error "indexed_up_to_lsn must be >= 0"
      | _ ->
      match get_or_create_space t ~model_id ~dims with
      | Error _ as e -> e
      | Ok (sp, created) ->
          let rec validate acc = function
            | [] -> Ok (List.rev acc)
            | (e : entry_input) :: rest ->
                if e.rev <= 0L || e.lsn <= 0L then
                  Error (Printf.sprintf "entry %s:%s rev and lsn must be positive" e.entity_type e.key)
                else if not (valid_token e.stream && valid_token e.entity_type
                             && valid_token e.key && valid_token e.field) then
                  Error "entry identifiers must be non-empty and free of tabs/newlines"
                else if Array.length e.vector <> dims then
                  Error (Printf.sprintf "entry %s:%s vector length %d <> dims %d"
                           e.entity_type e.key (Array.length e.vector) dims)
                else
                  match normalize e.vector with
                  | Error msg -> Error (Printf.sprintf "entry %s:%s: %s" e.entity_type e.key msg)
                  | Ok unit_v ->
                      let bin = encode_binary ~signs:sp.signs ~pad_dims:sp.pad_dims unit_v in
                      let int8, scale = encode_int8 unit_v in
                      validate ((e, { bin; int8; scale }) :: acc) rest
          in
          (match validate [] entries with
          | Error _ as e -> e
          | Ok encoded ->
              let frames = ref [] in
              List.iter
                (fun ((e : entry_input), enc) ->
                  put_encoded sp (e.stream, e.entity_type, e.key, e.rev, e.lsn) e.field enc;
                  if e.lsn > sp.indexed_up_to_lsn then sp.indexed_up_to_lsn <- e.lsn;
                  let f =
                    encode_entry_frame ~model_id ~dims ~stream:e.stream ~entity_type:e.entity_type
                      ~key:e.key ~rev:e.rev ~lsn:e.lsn ~field:e.field enc
                  in
                  frames := f :: !frames)
                encoded;
              (match indexed_up_to_lsn with
              | Some cursor when cursor > sp.indexed_up_to_lsn ->
                  sp.indexed_up_to_lsn <- cursor;
                  frames := encode_cursor_frame ~model_id ~dims ~lsn:cursor :: !frames
              | _ when created && !frames = [] ->
                  frames := encode_cursor_frame ~model_id ~dims ~lsn:sp.indexed_up_to_lsn :: !frames
              | _ -> ());
              Option.iter (fun p -> append_frames p (List.rev !frames)) t.path;
              Ok (space_to_stats sp)))

let spaces t =
  with_lock t (fun () ->
      Hashtbl.fold (fun _ sp acc -> space_to_stats sp :: acc) t.spaces []
      |> List.sort (fun (a : space_stats) b -> String.compare a.model_id b.model_id))

let rec take n acc = function
  | _ when n <= 0 -> List.rev acc
  | [] -> List.rev acc
  | x :: xs -> take (n - 1) (x :: acc) xs

let lookup_space_and_query t ~model_id ~query_vector =
  match Hashtbl.find_opt t.spaces model_id with
  | None -> Error (Printf.sprintf "unknown vector model_id '%s'" model_id)
  | Some sp ->
      if Array.length query_vector <> sp.dims then
        Error (Printf.sprintf "model '%s' expects query dims=%d, got %d"
                 model_id sp.dims (Array.length query_vector))
      else
        match normalize query_vector with
        | Error _ as e -> e
        | Ok q_unit -> Ok (sp, q_unit)

let search_rows t ~model_id ~query_vector ?vector_field ?(k = 10) rows =
  with_lock t (fun () ->
      match lookup_space_and_query t ~model_id ~query_vector with
      | Error _ as e -> e
      | Ok (sp, q_unit) ->
          let q_bin = encode_binary ~signs:sp.signs ~pad_dims:sp.pad_dims q_unit in
          let tail_count = ref 0 and scored_count = ref 0 and stage1 = ref [] in
          List.iter
            (fun (r : Reconstruct.rel_row) ->
              if r.lsn > sp.indexed_up_to_lsn then incr tail_count;
              match Hashtbl.find_opt sp.entries (r.stream, r.entity_type, r.key, r.rev, r.lsn) with
              | None -> ()
              | Some flist ->
                  let best = ref None in
                  List.iter
                    (fun (field, enc) ->
                      if match vector_field with None -> true | Some vf -> vf = field then (
                        incr scored_count;
                        let h = hamming q_bin enc.bin in
                        match !best with
                        | None -> best := Some (h, field, enc)
                        | Some (bh, _, _) when h < bh -> best := Some (h, field, enc)
                        | _ -> ()))
                    flist;
                  Option.iter (fun (h, field, enc) -> stage1 := (h, r, field, enc) :: !stage1) !best)
            rows;
          let k = min 10_000 (max 0 k) in
          let shortlist =
            !stage1
            |> List.sort (fun (h1, (r1 : Reconstruct.rel_row), _, _) (h2, r2, _, _) ->
                   match Int.compare h1 h2 with
                   | 0 -> compare (r1.entity_type, r1.key) (r2.entity_type, r2.key)
                   | c -> c)
            |> take (max 32 (k * 4)) []
          in
          let hits =
            shortlist
            |> List.map (fun (h, r, field, enc) ->
                   { row = r; score = dot_int8 q_unit enc.int8 enc.scale; hamming = h; matched_field = field })
            |> List.sort (fun a b ->
                   match Float.compare b.score a.score with
                   | 0 -> compare (a.row.entity_type, a.row.key) (b.row.entity_type, b.row.key)
                   | c -> c)
            |> take k []
          in
          Ok
            {
              model_id = sp.model_id; dims = sp.dims; indexed_up_to_lsn = sp.indexed_up_to_lsn;
              unindexed_tail_count = !tail_count; candidates_scored = !scored_count; hits;
            })

let rank_nodes t ~model_id ~query_vector ?vector_field (snap : Reconstruct.snapshot) nodes =
  with_lock t (fun () ->
      match lookup_space_and_query t ~model_id ~query_vector with
      | Error _ as e -> e
      | Ok (sp, q_unit) ->
          let scored =
            List.map
              (fun (n : Graph_walk.node_summary) ->
                match Hashtbl.find_opt sp.entries (snap.stream, n.entity_type, n.key, n.rev, n.lsn) with
                | None -> (n, None, None)
                | Some flist ->
                    let best = ref None in
                    List.iter
                      (fun (field, enc) ->
                        if match vector_field with None -> true | Some vf -> vf = field then
                          let s = dot_int8 q_unit enc.int8 enc.scale in
                          match !best with
                          | None -> best := Some (s, field)
                          | Some (bs, _) when s > bs -> best := Some (s, field)
                          | _ -> ())
                      flist;
                    match !best with None -> (n, None, None) | Some (s, f) -> (n, Some s, Some f))
              nodes
          in
          let sorted =
            List.sort
              (fun (n1, s1, _) (n2, s2, _) ->
                match (s1, s2) with
                | Some a, Some b -> (
                    match Float.compare b a with
                    | 0 -> compare (n1.Graph_walk.entity_type, n1.key) (n2.entity_type, n2.key)
                    | c -> c)
                | Some _, None -> -1
                | None, Some _ -> 1
                | None, None -> compare (n1.entity_type, n1.key) (n2.entity_type, n2.key))
              scored
          in
          Ok sorted)
