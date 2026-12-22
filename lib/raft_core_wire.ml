(* Canonical big-endian binary decoder and public codec for Raft_core values. *)

open Raft_core
include Raft_core_wire_enc

type cursor = { s : string; mutable pos : int }

let get_u8 c =
  if c.pos >= String.length c.s then failwith "truncated u8";
  let v = Char.code c.s.[c.pos] in
  c.pos <- c.pos + 1;
  v

let get_bool c =
  match get_u8 c with
  | 0 -> false
  | 1 -> true
  | x -> failwith (Printf.sprintf "invalid bool %d" x)

let get_u32 c =
  if c.pos + 4 > String.length c.s then failwith "truncated u32";
  let v = Int32.to_int (String.get_int32_be c.s c.pos) in
  c.pos <- c.pos + 4;
  if v < 0 then failwith "negative u32";
  v

let get_u64 c =
  if c.pos + 8 > String.length c.s then failwith "truncated u64";
  let v = String.get_int64_be c.s c.pos in
  c.pos <- c.pos + 8;
  v

let get_bytes c =
  let n = get_u32 c in
  if c.pos + n > String.length c.s then failwith "truncated bytes";
  let out = String.sub c.s c.pos n in
  c.pos <- c.pos + n;
  out

let get_opt c f = if get_bool c then Some (f c) else None
let get_opt_u64 c = get_opt c get_u64

let get_list c f =
  let n = get_u32 c in
  let rec loop acc = function 0 -> List.rev acc | k -> loop (f c :: acc) (k - 1) in
  loop [] n

let get_role c =
  match get_u8 c with
  | 0 -> Follower
  | 1 -> Pre_candidate
  | 2 -> Candidate
  | 3 -> Leader
  | x -> failwith (Printf.sprintf "invalid role %d" x)

let get_conf_state c =
  let voters = get_list c get_u64 in
  let learners = get_list c get_u64 in
  let voters_outgoing = get_list c get_u64 in
  let learners_next = get_list c get_u64 in
  let auto_leave = get_bool c in
  { voters; learners; voters_outgoing; learners_next; auto_leave }

let get_conf_change c =
  let changes =
    get_list c (fun c ->
        let tag = get_u8 c in
        let id = get_u64 c in
        match tag with
        | 0 -> Add_voter id
        | 1 -> Add_learner id
        | 2 -> Remove_node id
        | x -> failwith (Printf.sprintf "invalid conf_change_kind %d" x))
  in
  let transition =
    match get_u8 c with
    | 0 -> Auto
    | 1 -> Joint_explicit
    | 2 -> Joint_implicit
    | x -> failwith (Printf.sprintf "invalid conf_change_transition %d" x)
  in
  let context = get_bytes c in
  { changes; transition; context }

let get_hard_state c =
  let term = get_u64 c in
  let vote = get_opt_u64 c in
  let commit = get_u64 c in
  { term; vote; commit }

let get_entry c =
  let term = get_u64 c in
  let index = get_u64 c in
  let kind =
    match get_u8 c with
    | 0 -> Normal (get_bytes c)
    | 1 -> Conf_change (get_conf_change c)
    | x -> failwith (Printf.sprintf "invalid entry_kind %d" x)
  in
  { term; index; kind }

let get_snapshot_meta c =
  let index = get_u64 c in
  let term = get_u64 c in
  let conf_state = get_conf_state c in
  let lineage = get_bytes c in
  let committed_lsn = get_u64 c in
  let manifest_digest = get_bytes c in
  { index; term; conf_state; lineage; committed_lsn; manifest_digest }

let get_message c =
  let from_node = get_u64 c in
  let to_node = get_u64 c in
  let term = get_u64 c in
  let kind =
    match get_u8 c with
    | 0 ->
        let last_log_term = get_u64 c in
        Request_pre_vote { last_log_term; last_log_index = get_u64 c }
    | 1 -> Request_pre_vote_resp { rejected = get_bool c }
    | 2 ->
        let last_log_term = get_u64 c in
        let last_log_index = get_u64 c in
        Request_vote { last_log_term; last_log_index; force = get_bool c }
    | 3 -> Request_vote_resp { rejected = get_bool c }
    | 4 ->
        let prev_log_term = get_u64 c in
        let prev_log_index = get_u64 c in
        let entries = get_list c get_entry in
        Append_entries { prev_log_term; prev_log_index; entries; leader_commit = get_u64 c }
    | 5 ->
        let match_index = get_u64 c in
        let rejected = get_bool c in
        let reject_hint_index = get_u64 c in
        Append_entries_resp { match_index; rejected; reject_hint_index; reject_hint_term = get_u64 c }
    | 6 -> Heartbeat { context = get_bytes c }
    | 7 -> Heartbeat_resp { context = get_bytes c }
    | 8 -> Read_index_req { context = get_bytes c }
    | 9 ->
        let index = get_u64 c in
        Read_index_resp { index; context = get_bytes c }
    | 10 -> Install_snapshot { meta = get_snapshot_meta c }
    | 11 -> Timeout_now
    | x -> failwith (Printf.sprintf "invalid message_kind %d" x)
  in
  { from_node; to_node; term; kind }

let run_dec f s =
  try
    let c = { s; pos = 0 } in
    let v = f c in
    if c.pos <> String.length s then Error "trailing bytes" else Ok v
  with Failure msg -> Error msg

let decode_message = run_dec get_message
let decode_entry = run_dec get_entry
let decode_hard_state = run_dec get_hard_state
let decode_conf_state = run_dec get_conf_state
let decode_conf_change = run_dec get_conf_change
let decode_snapshot_meta = run_dec get_snapshot_meta
let decode_bool = run_dec get_bool

let decode_ready =
  run_dec (fun c ->
      let soft_state =
        get_opt c (fun c ->
            let leader = get_opt_u64 c in
            { leader; role = get_role c })
      in
      let hard_state = get_opt c get_hard_state in
      let read_states =
        get_list c (fun c ->
            let index = get_u64 c in
            { index; context = get_bytes c })
      in
      let entries = get_list c get_entry in
      let snapshot = get_opt c get_snapshot_meta in
      let committed_entries = get_list c get_entry in
      let messages = get_list c get_message in
      let persisted_messages = get_list c get_message in
      let must_sync = get_bool c in
      {
        soft_state;
        hard_state;
        read_states;
        entries;
        snapshot;
        committed_entries;
        messages;
        persisted_messages;
        must_sync;
      })

let decode_status =
  run_dec (fun c ->
      let id = get_u64 c in
      let role = get_role c in
      let leader = get_opt_u64 c in
      let term = get_u64 c in
      let commit = get_u64 c in
      let applied = get_u64 c in
      { id; role; leader; term; commit; applied })

let decode_error =
  run_dec (fun c ->
      match get_u8 c with
      | 0 -> Invalid_config (get_bytes c)
      | 1 -> Not_leader { leader_hint = get_opt_u64 c }
      | 2 -> Proposal_dropped (get_bytes c)
      | 3 -> Conf_change_in_progress
      | 4 -> Storage_failed (Storage_io (get_bytes c))
      | 5 -> Step_rejected (get_bytes c)
      | x -> Step_rejected (Printf.sprintf "unknown error tag %d" x))
