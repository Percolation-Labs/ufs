(** JSON encodings of frames, rows, edges, snapshots and checkpoints. *)

val frame_fields : Frame.t -> (string * Http_json.json) list
val frame_to_json : Frame.t -> Http_json.json
val rel_row_to_json : Reconstruct.rel_row -> Http_json.json
val graph_edge_to_json : Reconstruct.graph_edge -> Http_json.json
val ref_observation_to_json : Reconstruct.ref_observation -> Http_json.json
val snapshot_to_json : Reconstruct.snapshot -> Http_json.json
val checkpoint_to_json : Checkpoint.checkpoint -> Http_json.json
val node_summary_fields : Graph_walk.node_summary -> (string * Http_json.json) list
val node_summary_to_json : Graph_walk.node_summary -> Http_json.json
val space_stats_to_json : Vector_index.space_stats -> Http_json.json
