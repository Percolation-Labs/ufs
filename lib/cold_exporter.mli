type format = Ndjson | Arrow of string

val export :
  Disk_store.t -> dir:string -> format:format -> (string list, string) result
(** Export verified sealed segments only. Arrow carries the DuckDB executable.
    Sync output before atomically publishing a synced manifest binding source
    identity and output digest. A repeated export verifies existing artifacts;
    missing halves or conflicting content fail without replacing them.
    Own/serialize the store handle; normal store-open recovery is separate.
    Partial derived artifacts can be manually removed and regenerated. *)
