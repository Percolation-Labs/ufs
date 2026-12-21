val convert : executable:string -> source:string -> destination:string -> unit
(** Invoke installed DuckDB with its preinstalled nanoarrow extension, without
    shell interpolation or runtime downloads. Raise Failure on nonzero exit.
    Destination must not exist. Adapter lies outside the storage write path. *)
