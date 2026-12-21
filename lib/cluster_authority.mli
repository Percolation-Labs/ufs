type config = {
  lineage : string;
  stream : string;
  epoch : int64;
  qa : int;
  peers : Net_peer.peer_addr list;
}
(** Fixed single-coordinator identity and crash-recoverable intent. Caller must
    hold the coordinator Disk_store lock throughout load/save. This is not
    leader election or transferable writer authority. *)

type state = { config : config; pending : Frame.t option }

val load : dir:string -> (state option, string) result
(** Missing manifest returns None; malformed or corrupt state returns Error. *)

val save : dir:string -> state -> (unit, string) result
(** Sync temporary file, rename, sync directory. On Error the caller must stop
    issuing writes and reopen: publication may have happened. *)
