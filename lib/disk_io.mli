val write_all : Unix.file_descr -> bytes -> int -> int -> unit
val fsync_fd : Unix.file_descr -> unit
val ftruncate_fd : Unix.file_descr -> int -> unit
val read_exact_fd : Unix.file_descr -> bytes -> int -> int -> bool
val fsync_dir : string -> unit

val mkdir_p : string -> (unit, string) result
(** I/O failures propagate as Unix errors; sync failures are never ignored.
    Directory creation syncs its parent before reporting success. *)

module Fd_pool : sig
  type t
  val create : max_open:int -> t
  val with_fd : t -> id:int -> path:string -> (Unix.file_descr -> 'a) -> 'a
  val close : t -> unit
end
