(** Mutual X.509 authentication, ephemeral 2048-bit MODP Diffie-Hellman key
    agreement (RFC 3526 Group 14), and authenticated encrypted framing
    (ChaCha20 + Encrypt-then-MAC HMAC-SHA256) for Raft peer TCP sockets. *)

type config = {
  ca : Raft_x509.cert;
  cert : Raft_x509.cert;
  key : Raft_x509.rsa_priv;
  lineage : string;
  self_id : int64;
}

val load_config :
  ca_path:string ->
  cert_path:string ->
  key_path:string ->
  lineage:string ->
  self_id:int64 ->
  (config, string) result
(** Loads CA cert, node cert, and RSA private key from PEM files, eagerly
    verifying the node cert against the CA, [(lineage, self_id)], and key pair. *)

type channel

val peer_node_id : channel -> int64 option
(** Returns [Some peer_id] for an authenticated mTLS channel, or [None] for plaintext. *)

val fd : channel -> Unix.file_descr
(** Underlying socket file descriptor. *)

val wrap_plain : Unix.file_descr -> channel
(** Wraps a socket in plaintext mode delegating directly to [Raft_transport_wire]. *)

val handshake_client :
  config -> expected_peer_id:int64 -> Unix.file_descr -> (channel, string) result
(** Performs the [RMT1] mutual X.509 + ephemeral DH handshake as client,
    requiring the server's SPIFFE SAN to match [(config.lineage, expected_peer_id)]. *)

val handshake_server : config -> Unix.file_descr -> (channel, string) result
(** Performs the [RMT1] mutual X.509 + ephemeral DH handshake as server,
    authenticating the client's node ID from its CA-signed SPIFFE SAN. *)

val write_frame : channel -> tag:int -> string -> unit
(** Sends one frame. Plaintext delegates to [Raft_transport_wire.write_frame];
    encrypted uses ChaCha20 + HMAC-SHA256 with monotonic 64-bit sequence numbers.
    Raises [Failure] on write or overflow error. *)

val read_frame : channel -> (int * string, string) result
(** Receives and authenticates one frame. Plaintext delegates to
    [Raft_transport_wire.read_frame]; encrypted verifies sequence number and
    HMAC-SHA256 tag in constant time before decrypting. *)
