(** Minimal pure-OCaml HTTP and HTTPS JSON POST client for decision models.

    Plaintext [http://] URLs use direct [Unix] TCP sockets. TLS [https://] URLs
    use [curl] with argv-safe [Unix.open_process_args_full] and a mode-0600
    ephemeral config file for [Authorization] headers so credentials never
    appear in process argument lists. *)

val post_json :
  url:string ->
  timeout_s:float ->
  auth_header:string option ->
  string ->
  (string, string) result
