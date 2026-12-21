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
(** Derived sealed-segment metadata; CRC checked, rebuildable from committed
    records. *)

val build : id:int -> bytes:int -> Frame.t list -> t
val may_contain : valid_at:int64 -> t -> bool
val write : dir:string -> t -> unit
val read : dir:string -> id:int -> (t, string) result
val filename : int -> string
