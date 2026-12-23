(** Atomic endpoint-file discovery and Unix-socket lifeline lifecycle for
    managed [recollectd] instances. *)

type t

val write_endpoint :
  path:string ->
  host:string ->
  port:int ->
  stream:string ->
  lineage:string ->
  unit ->
  unit ->
  unit
(** Atomically write [{"url","host","port","stream","lineage","pid"}] to [path]
    via a sibling temp file and rename. Returns an idempotent cleanup thunk that
    unlinks [path] only if it still records this process's PID. *)

val start :
  path:string ->
  idle_shutdown_ms:int ->
  on_idle:(unit -> unit) ->
  unit ->
  t
(** Bind an [AF_UNIX] [SOCK_STREAM] listener at [path] (permissions [0o600]),
    unlinking a stale non-listening socket if present, and monitor connected
    clients on a background thread. Invokes [on_idle ()] once when zero clients
    remain connected continuously for at least [idle_shutdown_ms]. *)

val stop : t -> unit
(** Stop the monitor thread, close descriptors, and unlink the socket path.
    Idempotent. *)
