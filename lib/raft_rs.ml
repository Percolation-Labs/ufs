(* OCaml Raft_core.S adapter over tikv/raft-rs RawNode staticlib. *)

open Raft_core

type handle

external raw_create : string -> (handle, string) result = "caml_raft_rs_create"
external raw_call : handle -> int -> string -> (string, string) result = "caml_raft_rs_call"

type t = {
  handle : handle;
  log_view : log_view;
  mutable last_first_index : index;
}

let decode_err raw =
  match Raft_core_wire.decode_error raw with
  | Ok e -> e
  | Error msg -> Step_rejected ("ffi error decode: " ^ msg)

let call t op payload =
  match raw_call t.handle op payload with
  | Ok bytes -> Ok bytes
  | Error raw -> Error (decode_err raw)

let ( let* ) = Result.bind

let load_initial (lv : log_view) id =
  let map_s r = Result.map_error (fun e -> Storage_failed e) r in
  let* hs, cs = map_s (lv.initial_state ()) in
  let* first = map_s (lv.first_index ()) in
  let* last = map_s (lv.last_index ()) in
  let* snap =
    if first > 1L then
      match lv.snapshot_meta ~request_index:(Int64.pred first) ~to_node:id with
      | Ok s -> Ok (Some s)
      | Error e -> Error (Storage_failed e)
    else Ok None
  in
  let* entries =
    if last >= first then
      map_s (lv.entries ~lo:first ~hi:(Int64.succ last) ~max_bytes:max_int)
    else Ok []
  in
  Ok (hs, cs, snap, entries, first)

let create (cfg : config) (log_view : log_view) : (t, error) result =
  let* hs, cs, snap, entries, first = load_initial log_view cfg.id in
  let req = Raft_core_wire.encode_create_req cfg hs cs snap entries in
  match raw_create req with
  | Ok handle -> Ok { handle; log_view; last_first_index = first }
  | Error raw -> Error (decode_err raw)

let expect_ok msg = function
  | Ok v -> v
  | Error e ->
      let detail =
        match e with
        | Invalid_config s | Proposal_dropped s | Step_rejected s -> s
        | Not_leader _ -> "not leader"
        | Conf_change_in_progress -> "conf change in progress"
        | Storage_failed _ -> "storage failed"
      in
      failwith (msg ^ ": " ^ detail)

let tick t = ignore (expect_ok "raft_rs.tick" (call t 1 ""))

let step t msg =
  let* _ = call t 2 (Raft_core_wire.encode_message msg) in
  Ok ()

let propose t data =
  let* _ = call t 3 (Raft_core_wire.encode_bytes data) in
  Ok ()

let propose_conf_change t cc =
  let* _ = call t 4 (Raft_core_wire.encode_conf_change cc) in
  Ok ()

let apply_conf_change t cc =
  let* bytes = call t 5 (Raft_core_wire.encode_conf_change cc) in
  match Raft_core_wire.decode_conf_state bytes with
  | Ok cs -> Ok cs
  | Error msg -> Error (Step_rejected msg)

let read_index t ~context =
  let* _ = call t 6 (Raft_core_wire.encode_bytes context) in
  Ok ()

let transfer_leader t ~transferee =
  ignore (expect_ok "raft_rs.transfer_leader" (call t 13 (Raft_core_wire.encode_u64 transferee)))

let report_unreachable t id =
  ignore (expect_ok "raft_rs.report_unreachable" (call t 7 (Raft_core_wire.encode_u64 id)))

let report_snapshot t ~to_node ~ok =
  ignore
    (expect_ok "raft_rs.report_snapshot"
       (call t 8 (Raft_core_wire.encode_report_snapshot ~to_node ~ok)))

let has_ready t =
  let bytes = expect_ok "raft_rs.has_ready" (call t 9 "") in
  match Raft_core_wire.decode_bool bytes with
  | Ok b -> b
  | Error msg -> failwith ("raft_rs.has_ready: " ^ msg)

let ready t =
  let bytes = expect_ok "raft_rs.ready" (call t 10 "") in
  match Raft_core_wire.decode_ready bytes with
  | Ok rd -> rd
  | Error msg -> failwith ("raft_rs.ready: " ^ msg)

let advance t ack =
  let compact_to, snapshot =
    match t.log_view.first_index () with
    | Ok first when first > t.last_first_index ->
        t.last_first_index <- first;
        let snap_idx = Int64.pred first in
        let snap =
          match t.log_view.snapshot_meta ~request_index:snap_idx ~to_node:0L with
          | Ok s -> Some s
          | Error _ -> None
        in
        (Some snap_idx, snap)
    | _ -> (None, None)
  in
  let req = Raft_core_wire.encode_advance ack ~compact_to ~snapshot in
  ignore (expect_ok "raft_rs.advance" (call t 11 req))

let status t =
  let bytes = expect_ok "raft_rs.status" (call t 12 "") in
  match Raft_core_wire.decode_status bytes with
  | Ok st -> st
  | Error msg -> failwith ("raft_rs.status: " ^ msg)
