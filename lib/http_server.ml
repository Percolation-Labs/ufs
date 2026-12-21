(* HTTP endpoint dispatcher and TCP listener for a live Recollect store. *)

type request = Http_types.request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = Http_types.response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

type backend = Http_types.backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
}

open Http_response
open Http_read
open Http_views
open Http_write

let handle_request ?backend ?index store (req : request) =
  let backend = Option.value backend ~default:(Http_types.local_backend store) in
  let index = match index with
    | Some index -> index
    | None -> Secondary_index_live.create store
  in
  match (req.meth, req.path) with
  | "GET", "/" ->
      {
        status = 200;
        reason = "OK";
        content_type = "text/html; charset=utf-8";
        body = Http_console.html;
      }
  | "GET", "/health" -> handle_health store
  | "POST", "/v1/append" -> handle_append backend store req
  | "POST", "/v1/append-batch" -> handle_append_batch backend store req
  | "GET", "/v1/entity" -> handle_entity store req
  | "GET", "/v1/keys" -> handle_keys store req
  | "GET", "/v1/index" -> handle_index index store req
  | "GET", "/v1/graph" -> handle_graph store req
  | "GET", "/v1/checkpoints" -> handle_checkpoints_list store
  | "POST", "/v1/checkpoint" -> handle_checkpoint_save store req
  | "GET", "/v1/history" -> handle_history store req
  | "GET", "/v1/reconstruct" -> handle_reconstruct store req
  | "GET", "/v1/replay" -> handle_replay store req
  | "GET", "/v1/verify" -> handle_verify backend
  | _, ("/" | "/health" | "/v1/append" | "/v1/append-batch" | "/v1/entity" | "/v1/keys"
       | "/v1/index" | "/v1/graph" | "/v1/checkpoints" | "/v1/checkpoint"
       | "/v1/history" | "/v1/reconstruct" | "/v1/replay" | "/v1/verify") ->
      method_not_allowed ()
  | _ -> not_found ()

let serve ?(host = "127.0.0.1") ?(stop = ref false) ?on_ready ?backend ~port store =
  let index = Secondary_index_live.create store in
  let dispatch = handle_request ?backend ~index store in
  let addr = Unix.inet_addr_of_string host in
  let server_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close server_fd with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt server_fd Unix.SO_REUSEADDR true;
      Unix.bind server_fd (Unix.ADDR_INET (addr, port));
      Unix.listen server_fd 128;
      let bound_port =
        match Unix.getsockname server_fd with
        | Unix.ADDR_INET (_, p) -> p
        | Unix.ADDR_UNIX _ -> port
      in
      (match on_ready with Some f -> f bound_port | None -> ());
      let rec loop () =
        if !stop then ()
        else
          match Unix.select [ server_fd ] [] [] 0.5 with
          | [], _, _ -> loop ()
          | _ :: _, _, _ -> (
              match Unix.accept server_fd with
              | client_fd, _ ->
                  Http_io.handle_client dispatch client_fd;
                  loop ()
              | exception
                  Unix.Unix_error
                    ((Unix.EINTR | Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.ECONNABORTED), _, _) ->
                  loop ())
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      in
      loop ())
