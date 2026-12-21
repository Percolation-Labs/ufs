type t = {
  id : int;
  bytes : int;
  first_lsn : int64;
  last_lsn : int64;
  min_valid : int64 option;
  max_valid : int64 option;
  has_retractions : bool;
  digest : string;
}

let filename id = Printf.sprintf "seg-%08d.idx" id

let build ~id ~bytes frames =
  let min_valid =
    List.fold_left
      (fun a (f : Frame.t) ->
        Some
          (Option.fold ~none:f.valid_from_ms
             ~some:(Int64.min f.valid_from_ms)
             a))
      None frames
  in
  let max_valid =
    if List.exists (fun (f : Frame.t) -> f.valid_to_ms = None) frames then None
    else
      List.fold_left
        (fun a (f : Frame.t) ->
          Option.map
            (fun n -> Option.fold ~none:n ~some:(Int64.max n) a)
            f.valid_to_ms)
        None frames
  in
  {
    id;
    bytes;
    first_lsn = (match frames with [] -> 0L | f :: _ -> f.Frame.lsn);
    last_lsn = (match List.rev frames with [] -> 0L | f :: _ -> f.Frame.lsn);
    min_valid;
    max_valid;
    has_retractions =
      List.exists
        (fun (f : Frame.t) ->
          match f.kind with Frame.Retract _ -> true | _ -> false)
        frames;
    digest = Crc.blake2b_256_hex (List.map Frame.digest_material frames);
  }

let may_contain ~valid_at t =
  t.has_retractions
  || Option.fold ~none:true ~some:(fun n -> valid_at >= n) t.min_valid
     && Option.fold ~none:true ~some:(fun n -> valid_at < n) t.max_valid

let bound = function None -> "*" | Some n -> Int64.to_string n

let encode t =
  Printf.sprintf "RCIX1\n%d\n%d\n%Ld\n%Ld\n%s\n%s\n%b\n%s\n" t.id t.bytes
    t.first_lsn t.last_lsn (bound t.min_valid) (bound t.max_valid)
    t.has_retractions t.digest

let write ~dir t =
  let body = encode t in
  let bytes =
    Bytes.of_string (body ^ Printf.sprintf "%08lx\n" (Crc.crc32c body))
  in
  let path = Filename.concat dir (filename t.id) in
  let tmp = path ^ ".tmp" in
  let fd =
    Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Disk_io.write_all fd bytes 0 (Bytes.length bytes);
      Disk_io.fsync_fd fd);
  Unix.rename tmp path;
  Disk_io.fsync_dir dir

let parse_bound = function "*" -> None | s -> Some (Int64.of_string s)

let read ~dir ~id =
  try
    let raw =
      In_channel.with_open_bin
        (Filename.concat dir (filename id))
        In_channel.input_all
    in
    match String.split_on_char '\n' raw with
    | [ "RCIX1"; i; b; first; last; lo; hi; retract; digest; crc; "" ] ->
        let t =
          {
            id = int_of_string i;
            bytes = int_of_string b;
            first_lsn = Int64.of_string first;
            last_lsn = Int64.of_string last;
            min_valid = parse_bound lo;
            max_valid = parse_bound hi;
            has_retractions = bool_of_string retract;
            digest;
          }
        in
        if
          t.id <> id || t.bytes < 8
          || Printf.sprintf "%08lx" (Crc.crc32c (encode t)) <> crc
        then Error "invalid segment index"
        else Ok t
    | _ -> Error "invalid segment index encoding"
  with Sys_error e | Failure e | Invalid_argument e -> Error e
