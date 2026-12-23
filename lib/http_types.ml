(* HTTP request/response/backend types, limits and request-id minting. *)

type request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

type backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
  read_barrier : unit -> (unit, string) result;
  require_request_id : bool;
  with_store : 'a. (Disk_store.t -> 'a) -> 'a;
  raft_admin : request -> response option;
}

let local_backend store = {
  append = Disk_store.append store;
  append_batch = Disk_store.append_batch store;
  verify = (fun () -> Disk_store.verify_disk store);
  read_barrier = (fun () -> Ok ());
  require_request_id = false;
  with_store = (fun f -> f store);
  raft_admin = (fun _ -> None);
}

let max_header_bytes = 65536
let max_body_bytes = 16 * 1024 * 1024

let now_ms () = Int64.of_float (Unix.gettimeofday () *. 1000.0)

let req_seq = ref 0

let next_request_id () =
  incr req_seq;
  Printf.sprintf "req-%Ld-%d" (now_ms ()) !req_seq
