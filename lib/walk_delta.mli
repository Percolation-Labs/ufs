(** Immutable copy-on-write delta overlay for [Walk_index.t] so live writes
    advance 500K-1M node graph & text indexes in < 2 ms without full rebuilds. *)

type node_id = string * string * string

type t = {
  row_ov : (node_id, Reconstruct.rel_row option) Hashtbl.t;
  out_adj_ov : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  in_adj_ov : (node_id, Reconstruct.graph_edge list) Hashtbl.t;
  out_deg_ov : (node_id, int) Hashtbl.t;
  in_deg_ov : (node_id, int) Hashtbl.t;
  touched_types : (string, unit) Hashtbl.t;
}

val observe_touched :
  lookup_row:(node_id -> Reconstruct.rel_row option) ->
  lookup_out:(node_id -> Reconstruct.graph_edge list) ->
  (node_id, unit) Hashtbl.t ->
  Reconstruct.ref_observation list

val build :
  base_find_row:(node_id -> Reconstruct.rel_row option) ->
  base_out_adj:(node_id -> Reconstruct.graph_edge list) ->
  base_in_adj:(node_id -> Reconstruct.graph_edge list) ->
  prev_delta:t option ->
  stream:string ->
  delta_frames:Frame.t list ->
  (t * Reconstruct.rel_row list * node_id list) option
(** Compute an immutable copy-on-write overlay from [delta_frames] (returning
    [None] if any delta frame is a [Frame.Retract]). Also returns the list of
    added/updated rows and the list of all affected [node_id]s. *)
