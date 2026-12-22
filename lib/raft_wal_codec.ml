(* Framed CRC32C binary codec for Raft_wal state and log files. *)

open Disk_io
open Raft_core

let state_magic = "RCLS\000\001\000\000"
let log_magic = "RCLW\000\001\000\000"

let encode_state hs cs first_idx snap =
  let b = Buffer.create 128 in
  Buffer.add_string b state_magic;
  let put_u32 v =
    let t = Bytes.create 4 in
    Bytes.set_int32_be t 0 (Int32.of_int v);
    Buffer.add_bytes b t
  in
  let put_u64 v =
    let t = Bytes.create 8 in
    Bytes.set_int64_be t 0 v;
    Buffer.add_bytes b t
  in
  let put_s s =
    put_u32 (String.length s);
    Buffer.add_string b s
  in
  put_s (Raft_core_wire.encode_hard_state hs);
  put_s (Raft_core_wire.encode_conf_state cs);
  put_u64 first_idx;
  (match snap with
  | None -> Buffer.add_uint8 b 0
  | Some s ->
      Buffer.add_uint8 b 1;
      put_s (Raft_core_wire.encode_snapshot_meta s));
  let body = Buffer.contents b in
  let crc = Crc.crc32c body in
  let out = Bytes.create (String.length body + 4) in
  Bytes.blit_string body 0 out 0 (String.length body);
  Bytes.set_int32_be out (String.length body) crc;
  out

let decode_state buf =
  let len = Bytes.length buf in
  if len < 20 then Error "raft_state.rcl truncated"
  else if Bytes.sub_string buf 0 8 <> state_magic then Error "raft_state.rcl invalid magic"
  else
    let body = len - 4 in
    if Bytes.get_int32_be buf body <> Crc.crc32c (Bytes.sub_string buf 0 body) then
      Error "raft_state.rcl checksum mismatch"
    else
      try
        let pos = ref 8 in
        let get_s () =
          if !pos + 4 > body then failwith "truncated state field";
          let n = Int32.to_int (Bytes.get_int32_be buf !pos) in
          pos := !pos + 4;
          if n < 0 || !pos + n > body then failwith "invalid state field length";
          let s = Bytes.sub_string buf !pos n in
          pos := !pos + n;
          s
        in
        let hs =
          match Raft_core_wire.decode_hard_state (get_s ()) with
          | Ok v -> v
          | Error e -> failwith e
        in
        let cs =
          match Raft_core_wire.decode_conf_state (get_s ()) with
          | Ok v -> v
          | Error e -> failwith e
        in
        if !pos + 9 > body then failwith "truncated first_idx";
        let first_idx = Bytes.get_int64_be buf !pos in
        pos := !pos + 8;
        let snap =
          match Bytes.get_uint8 buf !pos with
          | 0 ->
              incr pos;
              None
          | 1 ->
              incr pos;
              (match Raft_core_wire.decode_snapshot_meta (get_s ()) with
              | Ok s -> Some s
              | Error e -> failwith e)
          | _ -> failwith "invalid snapshot tag"
        in
        if !pos <> body then failwith "trailing bytes in raft_state.rcl";
        Ok (hs, cs, first_idx, snap)
      with Failure msg -> Error msg

let frame_entry (e : entry) =
  let raw = Raft_core_wire.encode_entry e in
  let len = String.length raw in
  let buf = Bytes.create (8 + len) in
  Bytes.set_int32_be buf 0 (Int32.of_int len);
  Bytes.blit_string raw 0 buf 4 len;
  let crc = Crc.crc32c (Bytes.sub_string buf 0 (4 + len)) in
  Bytes.set_int32_be buf (4 + len) crc;
  buf

let scan_log fd ~commit_idx =
  let size = (Unix.fstat fd).Unix.st_size in
  if size < 8 then Error "raft_log.rcl truncated header"
  else
    let buf = Bytes.create size in
    ignore (Unix.lseek fd 0 Unix.SEEK_SET);
    if not (read_exact_fd fd buf 0 size) then Error "raft_log.rcl short read"
    else if Bytes.sub_string buf 0 8 <> log_magic then Error "raft_log.rcl invalid magic"
    else
      let rec loop pos acc =
        if pos = size then Ok (List.rev acc, pos)
        else if pos + 8 > size then Error ("torn tail", List.rev acc, pos)
        else
          let len = Int32.to_int (Bytes.get_int32_be buf pos) in
          if len < 0 || pos + 8 + len > size then Error ("torn tail", List.rev acc, pos)
          else
            let expected_crc = Bytes.get_int32_be buf (pos + 4 + len) in
            let actual_crc = Crc.crc32c (Bytes.sub_string buf pos (4 + len)) in
            if expected_crc <> actual_crc then Error ("crc mismatch", List.rev acc, pos)
            else
              match Raft_core_wire.decode_entry (Bytes.sub_string buf (pos + 4) len) with
              | Error msg -> Error (msg, List.rev acc, pos)
              | Ok e ->
                  let kept = List.filter (fun (x : entry) -> x.index < e.index) acc in
                  loop (pos + 8 + len) (e :: kept)
      in
      match loop 8 [] with
      | Ok (ents, valid_end) -> Ok (ents, valid_end, false)
      | Error (reason, ents, valid_end) ->
          let last_valid =
            match List.rev ents with (e : entry) :: _ -> e.index | [] -> 0L
          in
          if last_valid < commit_idx then
            Error (Printf.sprintf "corrupt committed raft log (%s at %d)" reason valid_end)
          else Ok (ents, valid_end, true)
