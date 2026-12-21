type t
(** UFS-OWNER-1: cooperative exclusive ownership of an existing local directory.
    The persistent [.writer.lock] file must never be unlinked/replaced while a
    store is in use. Requires a filesystem supporting POSIX record locks.
    Directory inode identity covers symlink aliases. *)

val acquire : dir:string -> (t, string) result
(** Nonblocking; rejects another handle in this process or another process.
    Acquiring after fork discards copied registry/descriptors in the child. Do
    not fork while another domain is executing this module. *)

val release : t -> unit
(** Idempotent. Closing or process death releases ownership. An inherited token
    cannot release a parent's ownership. *)
