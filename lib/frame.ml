(* Immutable bitemporal record frame with prev_key_lsn, typed graph refs, and chained CRCs. *)

type kind =
  | Live
  | Tombstone
  | Omitted of { size : int; digest_hex : string; reason : string }

type ref_edge = {
  edge_kind : string;
  target_type : string;
  target_key : string;
  target_rev : int64 option;
}

type t = {
  epoch : int64;
  lsn : int64;
  prev_key_lsn : int64 option;
  rev : int64;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : kind;
  refs : ref_edge list;
  payload : string;
  header_crc : int32;
  payload_crc : int32;
  prev_frame_crc : int32;
  chain_crc : int32;
}

let composite_key ~entity_type ~key = entity_type ^ ":" ^ key

let kind_tag = function
  | Live -> "LIVE"
  | Tombstone -> "TOMBSTONE"
  | Omitted { size; digest_hex; reason } ->
      Printf.sprintf "OMITTED(%d,%s,%s)" size digest_hex reason

let serialize_refs refs =
  refs
  |> List.map (fun r ->
         let rev_s = match r.target_rev with None -> "*" | Some v -> Int64.to_string v in
         Printf.sprintf "%s->%s:%s@%s" r.edge_kind r.target_type r.target_key rev_s)
  |> String.concat ";"

let header_wire ~epoch ~lsn ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms ~valid_to_ms
    ~entity_type ~key ~kind ~refs =
  let prev_s = match prev_key_lsn with None -> "none" | Some v -> Int64.to_string v in
  let vto_s = match valid_to_ms with None -> "inf" | Some v -> Int64.to_string v in
  Printf.sprintf "%Ld|%Ld|%s|%Ld|%Ld|%Ld|%s|%s|%s|%s|%s"
    epoch lsn prev_s rev commit_ts_ms valid_from_ms vto_s entity_type key
    (kind_tag kind) (serialize_refs refs)

let make ~epoch ~lsn ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms ?valid_to_ms
    ~entity_type ~key ?(kind = Live) ?(refs = []) ~prev_frame_crc payload : t =
  let hwire =
    header_wire ~epoch ~lsn ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms
      ~valid_to_ms ~entity_type ~key ~kind ~refs
  in
  let header_crc = Crc.crc32c hwire in
  let payload_crc = Crc.crc32c payload in
  let chain_crc = Crc.chain ~prev_crc:prev_frame_crc ~header_crc ~payload_crc in
  {
    epoch;
    lsn;
    prev_key_lsn;
    rev;
    commit_ts_ms;
    valid_from_ms;
    valid_to_ms;
    entity_type;
    key;
    kind;
    refs;
    payload;
    header_crc;
    payload_crc;
    prev_frame_crc;
    chain_crc;
  }

let verify ~expected_prev_crc (f : t) : bool =
  let hwire =
    header_wire ~epoch:f.epoch ~lsn:f.lsn ~prev_key_lsn:f.prev_key_lsn ~rev:f.rev
      ~commit_ts_ms:f.commit_ts_ms ~valid_from_ms:f.valid_from_ms
      ~valid_to_ms:f.valid_to_ms ~entity_type:f.entity_type ~key:f.key
      ~kind:f.kind ~refs:f.refs
  in
  let hcrc = Crc.crc32c hwire in
  let pcrc = Crc.crc32c f.payload in
  let ccrc = Crc.chain ~prev_crc:expected_prev_crc ~header_crc:hcrc ~payload_crc:pcrc in
  f.prev_frame_crc = expected_prev_crc
  && f.header_crc = hcrc
  && f.payload_crc = pcrc
  && f.chain_crc = ccrc

let is_valid_at ~valid_at (f : t) : bool =
  f.valid_from_ms <= valid_at
  && match f.valid_to_ms with None -> true | Some vt -> valid_at < vt

let digest_material (f : t) : string =
  Printf.sprintf "%Ld:%08lx:%08lx:%08lx:%s" f.lsn f.header_crc f.payload_crc f.chain_crc
    f.payload
