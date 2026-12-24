(* Derived off-Raft vector predicate index backed by Vector_codec quantization,
   CRC32C-verified binary sidecar (vectors.rcl), and optional read-only Bigarray
   mmap snapshot (Vector_mmap) for ~1 ms off-heap restarts. *)

open Vector_codec

type entry_input = { stream : string; entity_type : string; key : string; rev : int64; lsn : int64; field : string; vector : float array }
type space_stats = { model_id : string; dims : int; entry_count : int; indexed_up_to_lsn : int64; binary_bytes_per_vec : int }
type scored_row = { row : Reconstruct.rel_row; score : float; hamming : int; matched_field : string }
type search_result = { model_id : string; dims : int; indexed_up_to_lsn : int64; unindexed_tail_count : int; candidates_scored : int; hits : scored_row list }

module Int_tbl = Hashtbl.Make (struct
  type t = int
  let equal = Int.equal
  let hash (x : int) = (x lxor (x lsr 16)) land max_int
end)

type row_entry = { stream : string; entity_type : string; key : string; rev : int64; lsn : int64; mutable fields : (string * encoded_vec) list }
type space = {
  model_id : string; dims : int; pad_dims : int; signs : float array;
  entries : row_entry list Int_tbl.t; mutable entry_count : int; mutable indexed_up_to_lsn : int64;
  mutable flat : Vector_flat.t option; mutable mmap : Vector_mmap.t option; mutable delta_ver : int;
}
type t = { path : string option; ivf_nlist : int option; ivf_nprobe : int option; mu : Mutex.t; spaces : (string, space) Hashtbl.t }

let get_or_create_space t ~model_id ~dims : (space * bool, string) result =
  if not (valid_token model_id) then Error "invalid model_id"
  else if dims <= 0 || dims > 16384 then Error "dims must be in 1..16384"
  else match Hashtbl.find_opt t.spaces model_id with
  | Some sp -> if sp.dims <> dims then Error (Printf.sprintf "model '%s' expects dims=%d, got %d" model_id sp.dims dims) else Ok (sp, false)
  | None ->
      let pad_dims = next_pow2 dims in
      let sp = { model_id; dims; pad_dims; signs = deterministic_signs ~model_id ~pad_dims;
                 entries = Int_tbl.create 64; entry_count = 0; indexed_up_to_lsn = 0L; flat = None; mmap = None; delta_ver = 0 } in
      Hashtbl.replace t.spaces model_id sp; Ok (sp, true)

let same_row (e : row_entry) stream entity_type key rev lsn =
  Int64.equal e.lsn lsn && Int64.equal e.rev rev && String.equal e.key key && String.equal e.entity_type entity_type && String.equal e.stream stream

let rec match_fields stream entity_type key rev lsn = function
  | [] -> [] | (e : row_entry) :: rest -> if same_row e stream entity_type key rev lsn then e.fields else match_fields stream entity_type key rev lsn rest

let find_fields sp stream entity_type key rev lsn =
  match Int_tbl.find sp.entries (Int64.to_int lsn) with exception Not_found -> [] | bucket -> match_fields stream entity_type key rev lsn bucket

let put_encoded sp stream entity_type key rev lsn field enc =
  sp.flat <- None; sp.delta_ver <- sp.delta_ver + 1;
  let k = Int64.to_int lsn in
  let bucket = match Int_tbl.find sp.entries k with exception Not_found -> [] | b -> b in
  let rec update = function
    | [] ->
        Int_tbl.replace sp.entries k ({ stream; entity_type; key; rev; lsn; fields = [ (field, enc) ] } :: bucket);
        sp.entry_count <- sp.entry_count + 1
    | (e : row_entry) :: rest ->
        if same_row e stream entity_type key rev lsn then (
          let existed = List.exists (fun (f, _) -> String.equal f field) e.fields in
          e.fields <- (field, enc) :: List.filter (fun (f, _) -> not (String.equal f field)) e.fields;
          if not existed then sp.entry_count <- sp.entry_count + 1)
        else update rest
  in update bucket

let space_to_stats sp : space_stats =
  { model_id = sp.model_id; dims = sp.dims; entry_count = sp.entry_count;
    indexed_up_to_lsn = sp.indexed_up_to_lsn; binary_bytes_per_vec = ((sp.pad_dims + 63) / 64) * 8 }

let append_frames path frames =
  if frames <> [] then
    let oc = open_out_gen [ Open_creat; Open_append; Open_binary ] 0o644 path in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> List.iter (output_string oc) frames; flush oc)

let apply_record t = function
  | Cursor { model_id; dims; lsn } -> (match get_or_create_space t ~model_id ~dims with Ok (sp, _) when Int64.compare lsn sp.indexed_up_to_lsn > 0 -> sp.indexed_up_to_lsn <- lsn | _ -> ())
  | Entry { model_id; dims; stream; entity_type; key; rev; lsn; field; enc } -> (
      match get_or_create_space t ~model_id ~dims with
      | Ok (sp, _) -> put_encoded sp stream entity_type key rev lsn field enc; if Int64.compare lsn sp.indexed_up_to_lsn > 0 then sp.indexed_up_to_lsn <- lsn
      | Error _ -> ())

let is_hex_byte b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102) || (b >= 65 && b <= 70)

let read_binary_record ic pos file_len =
  if file_len - pos < 13 then None
  else match really_input_string ic 7 with
  | exception End_of_file -> None
  | hdr when hdr.[0] = bin_magic.[1] && hdr.[1] = bin_magic.[2] && hdr.[2] = bin_magic.[3] -> (
      match Int32.unsigned_to_int (String.get_int32_be hdr 3) with
      | Some plen when plen >= 1 && plen <= max_frame_payload && plen + 4 <= file_len - pos_in ic -> (
          match let p = really_input_string ic plen in (p, really_input_string ic 4) with
          | exception End_of_file -> None
          | p, c when String.get_int32_be c 0 = Crc.crc32c p -> decode_binary_payload p | _ -> None)
      | _ -> None)
  | _ -> None

let replay_sidecar ?(start_pos = 0) t path =
  if Sys.file_exists path then
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        let file_len = in_channel_length ic in
        if start_pos > 0 && start_pos <= file_len then seek_in ic start_pos;
        let rec loop () =
          let pos = pos_in ic in
          if pos < file_len then match input_byte ic with
          | exception End_of_file -> ()
          | b0 when b0 = Char.code bin_magic.[0] -> (match read_binary_record ic pos file_len with Some r -> apply_record t r; loop () | None -> ())
          | b0 when is_hex_byte b0 -> (seek_in ic pos; match input_line ic with exception End_of_file -> () | line -> Option.iter (apply_record t) (decode_line line); loop ())
          | _ -> ()
        in loop ())

let try_attach_mmap t path =
  let fsize = if Sys.file_exists path then (Unix.stat path).Unix.st_size else 0 in
  match Vector_mmap.open_ro ~path:(Vector_mmap.mmap_path_of path) with
  | Ok vm when Int64.to_int (Vector_mmap.source_size vm) <= fsize && (Option.is_none t.ivf_nlist || Vector_mmap.nlist vm > 0) -> (
      match get_or_create_space t ~model_id:(Vector_mmap.model_id vm) ~dims:(Vector_mmap.dims vm) with
      | Ok (sp, _) ->
          sp.mmap <- Some vm; sp.entry_count <- Vector_mmap.n_slots vm; sp.indexed_up_to_lsn <- Vector_mmap.indexed_up_to_lsn vm;
          replay_sidecar ~start_pos:(Int64.to_int (Vector_mmap.source_size vm)) t path; true
      | Error _ -> false)
  | _ -> false

let create ?path ?ivf_nlist ?ivf_nprobe () =
  let t = { path; ivf_nlist; ivf_nprobe; mu = Mutex.create (); spaces = Hashtbl.create 8 } in
  Option.iter (fun p -> if not (try_attach_mmap t p) then replay_sidecar t p) path; t

let with_lock t f = Mutex.lock t.mu; Fun.protect ~finally:(fun () -> Mutex.unlock t.mu) f

let upsert_batch t ~model_id ~dims ?indexed_up_to_lsn entries =
  with_lock t (fun () ->
      match indexed_up_to_lsn with Some c when c < 0L -> Error "indexed_up_to_lsn must be >= 0" | _ ->
      match get_or_create_space t ~model_id ~dims with Error _ as e -> e | Ok (sp, created) ->
          let rec validate acc = function
            | [] -> Ok (List.rev acc)
            | (e : entry_input) :: rest ->
                if e.rev <= 0L || e.lsn <= 0L then Error (Printf.sprintf "entry %s:%s rev and lsn must be positive" e.entity_type e.key)
                else if not (valid_token e.stream && valid_token e.entity_type && valid_token e.key && valid_token e.field) then Error "entry identifiers must be non-empty and free of tabs/newlines"
                else if Array.length e.vector <> dims then Error (Printf.sprintf "entry %s:%s vector length %d <> dims %d" e.entity_type e.key (Array.length e.vector) dims)
                else match normalize e.vector with Error msg -> Error (Printf.sprintf "entry %s:%s: %s" e.entity_type e.key msg)
                | Ok unit_v ->
                    let bin = encode_binary ~signs:sp.signs ~pad_dims:sp.pad_dims unit_v and int8, scale = encode_int8 unit_v in
                    validate ((e, make_encoded ~bin ~int8 ~scale) :: acc) rest
          in
          match validate [] entries with Error _ as e -> e | Ok encoded ->
              let frames = ref [] in
              List.iter (fun ((e : entry_input), enc) ->
                  put_encoded sp e.stream e.entity_type e.key e.rev e.lsn e.field enc;
                  if Int64.compare e.lsn sp.indexed_up_to_lsn > 0 then sp.indexed_up_to_lsn <- e.lsn;
                  frames := encode_entry_frame ~model_id ~dims ~stream:e.stream ~entity_type:e.entity_type ~key:e.key ~rev:e.rev ~lsn:e.lsn ~field:e.field enc :: !frames) encoded;
              (match indexed_up_to_lsn with
              | Some cursor when cursor > sp.indexed_up_to_lsn -> sp.indexed_up_to_lsn <- cursor; frames := encode_cursor_frame ~model_id ~dims ~lsn:cursor :: !frames
              | _ when created && !frames = [] -> frames := encode_cursor_frame ~model_id ~dims ~lsn:sp.indexed_up_to_lsn :: !frames | _ -> ());
              Option.iter (fun p -> append_frames p (List.rev !frames)) t.path;
              Ok (space_to_stats sp))

let spaces t = with_lock t (fun () -> Hashtbl.fold (fun _ sp acc -> space_to_stats sp :: acc) t.spaces [] |> List.sort (fun (a : space_stats) b -> String.compare a.model_id b.model_id))

let save_mmap t =
  with_lock t (fun () ->
      match t.path with None -> Error "save_mmap requires a persisted path"
      | Some p -> match Hashtbl.fold (fun _ sp acc -> sp :: acc) t.spaces [] with
          | [ sp ] when sp.mmap = None ->
              let src_sz = if Sys.file_exists p then Int64.of_int (Unix.stat p).Unix.st_size else 0L in
              let mpath = Vector_mmap.mmap_path_of p in
              let iter f = Int_tbl.iter (fun lsn b -> f lsn (List.map (fun e -> (e.stream, e.entity_type, e.key, e.rev, e.fields)) b)) sp.entries in
              Result.map (fun vm -> sp.mmap <- Some vm; Int_tbl.clear sp.entries; sp.flat <- None; mpath)
                (Vector_mmap.save ~path:mpath ~source_size:src_sz ~model_id:sp.model_id ~dims:sp.dims
                   ~pad_dims:sp.pad_dims ~indexed_up_to_lsn:sp.indexed_up_to_lsn ?ivf_nlist:t.ivf_nlist ~entry_count:sp.entry_count ~iter ())
          | [ _ ] -> Ok (Vector_mmap.mmap_path_of p) | _ -> Error "save_mmap supports single-model vector stores")

let rec take n acc = function _ when n <= 0 -> List.rev acc | [] -> List.rev acc | x :: xs -> take (n - 1) (x :: acc) xs

let lookup_space_and_query t ~model_id ~query_vector =
  match Hashtbl.find_opt t.spaces model_id with
  | None -> Error (Printf.sprintf "unknown vector model_id '%s'" model_id)
  | Some sp -> if Array.length query_vector <> sp.dims then Error (Printf.sprintf "model '%s' expects query dims=%d, got %d" model_id sp.dims (Array.length query_vector))
               else match normalize query_vector with Error _ as e -> e | Ok q_unit -> Ok (sp, q_unit)

let cmp_row_key (r1 : Reconstruct.rel_row) (r2 : Reconstruct.rel_row) = match String.compare r1.entity_type r2.entity_type with 0 -> String.compare r1.key r2.key | c -> c
let cmp_stage1 (h1, r1, _, _) (h2, r2, _, _) = match Int.compare h1 h2 with 0 -> cmp_row_key r1 r2 | c -> c

let get_flat t sp =
  match sp.flat with Some _ as x -> x
  | None ->
      let x = Vector_flat.build ?ivf_nlist:t.ivf_nlist ~pad_dims:sp.pad_dims ~entry_count:sp.entry_count
          ~iter:(fun f -> Int_tbl.iter (fun lsn b -> f lsn (List.map (fun e -> (e.stream, e.entity_type, e.key, e.rev, e.fields)) b)) sp.entries) () in
      sp.flat <- x; x

type rescore_ref = Enc of encoded_vec | Mmap_slot of Vector_mmap.t * int

let search_rows t ~model_id ~query_vector ?vector_field ?(k = 10) rows =
  with_lock t (fun () ->
      match lookup_space_and_query t ~model_id ~query_vector with Error _ as e -> e
      | Ok (sp, q_unit) ->
          let q_bin32 = bin_to_u32 (encode_binary ~signs:sp.signs ~pad_dims:sp.pad_dims q_unit) in
          let k = min 10_000 (max 0 k) in let cap = max 32 (k * 4) in let limit = cap * 2 in
          let tail_count = ref 0 and scored_count = ref 0 and stage1 = ref [] and n_stage1 = ref 0 in
          let worst_h = ref max_int and worst_et = ref "" and worst_key = ref "" in
          let prune () =
            let rec keep n acc = function
              | ((h, (r : Reconstruct.rel_row), _, _) as x) :: _ when n = 1 -> worst_h := h; worst_et := r.entity_type; worst_key := r.key; List.rev (x :: acc)
              | x :: xs when n > 1 -> keep (n - 1) (x :: acc) xs | _ -> List.rev acc
            in stage1 := keep cap [] (List.sort cmp_stage1 !stage1); n_stage1 := cap
          in
          let maybe_push h (r : Reconstruct.rel_row) field ref_v =
            if h < !worst_h || (h = !worst_h && (let c = String.compare r.entity_type !worst_et in c < 0 || (c = 0 && String.compare r.key !worst_key < 0))) then
              (stage1 := (h, r, field, ref_v) :: !stage1; incr n_stage1; if !n_stage1 >= limit then prune ())
          in
          let rec scan_fields (r : Reconstruct.rel_row) seen bh bf be = function
            | [] -> if seen then maybe_push bh r bf (Enc be)
            | (field, enc) :: rest ->
                if match vector_field with None -> true | Some vf -> String.equal vf field then (
                  incr scored_count; let h = hamming32 q_bin32 enc.bin32 in
                  if (not seen) || h < bh then scan_fields r true h field enc rest else scan_fields r true bh bf be rest)
                else scan_fields r seen bh bf be rest
          in
          let slow_row (r : Reconstruct.rel_row) =
            match find_fields sp r.stream r.entity_type r.key r.rev r.lsn with [] -> () | ((_, e0) :: _) as flist -> scan_fields r false max_int "" e0 flist
          in
          (match sp.mmap with
          | Some vm ->
              Vector_mmap.scan vm ?ivf_nprobe:t.ivf_nprobe ~delta_ver:sp.delta_ver ~indexed_up_to_lsn:sp.indexed_up_to_lsn
                ~q_bin32 ?vector_field ~is_overridden:(fun li -> Int_tbl.mem sp.entries li) ~worst_h ~tail_count ~scored_count
                ~on_hit:(fun h r fld slot -> maybe_push h r fld (Mmap_slot (vm, slot))) ~on_slow:slow_row rows
          | None -> (match get_flat t sp with
              | None -> List.iter (fun (r : Reconstruct.rel_row) -> if Int64.compare r.lsn sp.indexed_up_to_lsn > 0 then incr tail_count; slow_row r) rows
              | Some fc -> Vector_flat.scan fc ?ivf_nprobe:t.ivf_nprobe ~indexed_up_to_lsn:sp.indexed_up_to_lsn ~q_bin32 ?vector_field
                             ~worst_h ~tail_count ~scored_count ~on_hit:(fun h r f e -> maybe_push h r f (Enc e)) ~on_slow:slow_row rows));
          let hits =
            take cap [] (List.sort cmp_stage1 !stage1)
            |> List.map (fun (h, r, field, rv) ->
                   let score = match rv with Enc enc -> dot_int8 q_unit enc.int8 enc.scale | Mmap_slot (vm, s) -> Vector_mmap.dot_int8_slot vm ~q_unit ~slot:s in
                   { row = r; score; hamming = h; matched_field = field })
            |> List.sort (fun a b -> match Float.compare b.score a.score with 0 -> cmp_row_key a.row b.row | c -> c) |> take k []
          in
          Ok { model_id = sp.model_id; dims = sp.dims; indexed_up_to_lsn = sp.indexed_up_to_lsn;
               unindexed_tail_count = !tail_count; candidates_scored = !scored_count; hits })

let cmp_node_key (n1 : Graph_walk.node_summary) (n2 : Graph_walk.node_summary) = match String.compare n1.entity_type n2.entity_type with 0 -> String.compare n1.key n2.key | c -> c

let rank_nodes t ~model_id ~query_vector ?vector_field (snap : Reconstruct.snapshot) nodes =
  with_lock t (fun () ->
      match lookup_space_and_query t ~model_id ~query_vector with Error _ as e -> e
      | Ok (sp, q_unit) ->
          let scored = List.map (fun (n : Graph_walk.node_summary) ->
              match find_fields sp snap.stream n.entity_type n.key n.rev n.lsn with
              | [] -> (match sp.mmap with Some vm -> (match Vector_mmap.rank_row vm ~q_unit ?vector_field ~stream:snap.stream ~entity_type:n.entity_type ~key:n.key ~rev:n.rev ~lsn:n.lsn () with Some (s, f) -> (n, Some s, Some f) | None -> (n, None, None)) | None -> (n, None, None))
              | flist ->
                  let best = ref None in
                  List.iter (fun (field, enc) -> if match vector_field with None -> true | Some vf -> String.equal vf field then
                        let s = dot_int8 q_unit enc.int8 enc.scale in
                        match !best with None -> best := Some (s, field) | Some (bs, _) when s > bs -> best := Some (s, field) | _ -> ()) flist;
                  match !best with None -> (n, None, None) | Some (s, f) -> (n, Some s, Some f)) nodes
          in
          Ok (List.sort (fun (n1, s1, _) (n2, s2, _) ->
              match (s1, s2) with Some a, Some b -> (match Float.compare b a with 0 -> cmp_node_key n1 n2 | c -> c)
              | Some _, None -> -1 | None, Some _ -> 1 | None, None -> cmp_node_key n1 n2) scored))
