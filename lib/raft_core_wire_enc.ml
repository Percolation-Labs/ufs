(* Canonical big-endian binary encoder for Raft_core values. *)

open Raft_core

let put_u8 b v = Buffer.add_uint8 b v
let put_bool b v = put_u8 b (if v then 1 else 0)

let put_u32 b v =
  let tmp = Bytes.create 4 in
  Bytes.set_int32_be tmp 0 (Int32.of_int v);
  Buffer.add_bytes b tmp

let put_u64 b v =
  let tmp = Bytes.create 8 in
  Bytes.set_int64_be tmp 0 v;
  Buffer.add_bytes b tmp

let put_bytes b s =
  put_u32 b (String.length s);
  Buffer.add_string b s

let put_opt_u64 b = function
  | None -> put_bool b false
  | Some v ->
      put_bool b true;
      put_u64 b v

let put_list b f xs =
  put_u32 b (List.length xs);
  List.iter (f b) xs

let put_conf_state b (cs : conf_state) =
  put_list b put_u64 cs.voters;
  put_list b put_u64 cs.learners;
  put_list b put_u64 cs.voters_outgoing;
  put_list b put_u64 cs.learners_next;
  put_bool b cs.auto_leave

let put_conf_change b (cc : conf_change) =
  put_list b
    (fun b -> function
      | Add_voter id ->
          put_u8 b 0;
          put_u64 b id
      | Add_learner id ->
          put_u8 b 1;
          put_u64 b id
      | Remove_node id ->
          put_u8 b 2;
          put_u64 b id)
    cc.changes;
  put_u8 b
    (match cc.transition with
    | Auto -> 0
    | Joint_explicit -> 1
    | Joint_implicit -> 2);
  put_bytes b cc.context

let put_hard_state b (hs : hard_state) =
  put_u64 b hs.term;
  put_opt_u64 b hs.vote;
  put_u64 b hs.commit

let put_entry b (e : entry) =
  put_u64 b e.term;
  put_u64 b e.index;
  match e.kind with
  | Normal data ->
      put_u8 b 0;
      put_bytes b data
  | Conf_change cc ->
      put_u8 b 1;
      put_conf_change b cc

let put_snapshot_meta b (s : snapshot_meta) =
  put_u64 b s.index;
  put_u64 b s.term;
  put_conf_state b s.conf_state;
  put_bytes b s.lineage;
  put_u64 b s.committed_lsn;
  put_bytes b s.manifest_digest

let put_message b (m : message) =
  put_u64 b m.from_node;
  put_u64 b m.to_node;
  put_u64 b m.term;
  match m.kind with
  | Request_pre_vote { last_log_term; last_log_index } ->
      put_u8 b 0;
      put_u64 b last_log_term;
      put_u64 b last_log_index
  | Request_pre_vote_resp { rejected } ->
      put_u8 b 1;
      put_bool b rejected
  | Request_vote { last_log_term; last_log_index; force } ->
      put_u8 b 2;
      put_u64 b last_log_term;
      put_u64 b last_log_index;
      put_bool b force
  | Request_vote_resp { rejected } ->
      put_u8 b 3;
      put_bool b rejected
  | Append_entries { prev_log_term; prev_log_index; entries; leader_commit } ->
      put_u8 b 4;
      put_u64 b prev_log_term;
      put_u64 b prev_log_index;
      put_list b put_entry entries;
      put_u64 b leader_commit
  | Append_entries_resp { match_index; rejected; reject_hint_index; reject_hint_term } ->
      put_u8 b 5;
      put_u64 b match_index;
      put_bool b rejected;
      put_u64 b reject_hint_index;
      put_u64 b reject_hint_term
  | Heartbeat { context } ->
      put_u8 b 6;
      put_bytes b context
  | Heartbeat_resp { context } ->
      put_u8 b 7;
      put_bytes b context
  | Read_index_req { context } ->
      put_u8 b 8;
      put_bytes b context
  | Read_index_resp { index; context } ->
      put_u8 b 9;
      put_u64 b index;
      put_bytes b context
  | Install_snapshot { meta } ->
      put_u8 b 10;
      put_snapshot_meta b meta
  | Timeout_now -> put_u8 b 11

let put_config b (c : config) =
  put_u64 b c.id;
  put_u32 b c.election_tick;
  put_u32 b c.heartbeat_tick;
  put_u64 b c.applied;
  put_u32 b c.max_size_per_msg;
  put_u32 b c.max_inflight_msgs;
  put_bool b c.pre_vote;
  put_bool b c.check_quorum;
  put_u8 b (match c.read_only with Safe -> 0 | Lease_based -> 1)

let with_buf f =
  let b = Buffer.create 64 in
  f b;
  Buffer.contents b

let encode_create_req cfg hs cs snap entries =
  with_buf (fun b ->
      put_config b cfg;
      put_hard_state b hs;
      put_conf_state b cs;
      (match snap with
      | None -> put_bool b false
      | Some s ->
          put_bool b true;
          put_snapshot_meta b s);
      put_list b put_entry entries)

let encode_message m = with_buf (fun b -> put_message b m)
let encode_entry e = with_buf (fun b -> put_entry b e)
let encode_hard_state hs = with_buf (fun b -> put_hard_state b hs)
let encode_conf_state cs = with_buf (fun b -> put_conf_state b cs)
let encode_conf_change cc = with_buf (fun b -> put_conf_change b cc)
let encode_snapshot_meta s = with_buf (fun b -> put_snapshot_meta b s)
let encode_bytes s = with_buf (fun b -> put_bytes b s)
let encode_u64 v = with_buf (fun b -> put_u64 b v)

let encode_report_snapshot ~to_node ~ok =
  with_buf (fun b ->
      put_u64 b to_node;
      put_bool b ok)

let encode_advance (ack : advance_ack) ~compact_to ~snapshot =
  with_buf (fun b ->
      put_u64 b ack.persisted_index;
      put_u64 b ack.persisted_term;
      put_u64 b ack.applied_index;
      put_opt_u64 b compact_to;
      match snapshot with
      | None -> put_bool b false
      | Some s ->
          put_bool b true;
          put_snapshot_meta b s)
