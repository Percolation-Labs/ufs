(** Decoding of JSON append events into store append inputs. *)

val parse_append_input :
  ?require_request_id:bool ->
  ?resolve_rev:(entity_type:string -> key:string -> int64 option) ->
  default_stream:string ->
  now:int64 ->
  Http_json.json ->
  (Disk_store.append_input, string) result
(** Requires [schema], [author], [entity_type] and [key]. A missing
    [request_id] is minted; timestamps default to [now]; refs without a
    [target_stream] default to [default_stream]; refs with ["pin_latest": true]
    resolve [target_rev] via [resolve_rev]. *)
