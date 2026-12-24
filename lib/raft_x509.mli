(** Pure-OCaml X.509 v3 certificate parser, PKCS#1/PKCS#8 RSA private key
    loader, and SPIFFE SAN mutual-authentication verifier for Raft peers. *)

type rsa_pub = {
  n : string;
  e : string;
}

type rsa_priv = {
  n : string;
  d : string;
}

type cert = {
  raw_der : string;
  tbs_der : string;
  sig_bytes : string;
  sig_alg_oid : string;
  not_before : int64;
  not_after : int64;
  is_ca : bool;
  san_uris : string list;
  pub : rsa_pub;
}

val spiffe_uri : lineage:string -> node_id:int64 -> string
(** Formats ["spiffe://recollect/cluster/<lineage>/node/<node_id>"]. *)

val parse_spiffe_uri : string -> (string * int64) option
(** Extracts [(lineage, node_id)] from a Recollect SPIFFE URI with a strict
    positive [int64] node identifier. *)

val parse_cert_der : string -> (cert, string) result
(** Parses a DER-encoded X.509 certificate. *)

val parse_cert_pem : string -> (cert, string) result
(** Parses a PEM-encoded X.509 certificate ([CERTIFICATE]). *)

val parse_privkey_pem : string -> (rsa_priv, string) result
(** Parses a PEM-encoded RSA private key (PKCS#1 [RSA PRIVATE KEY] or PKCS#8
    [PRIVATE KEY]). *)

val verify_peer_cert :
  ?now:int64 ->
  ca:cert ->
  expected_lineage:string ->
  ?expected_node_id:int64 ->
  cert ->
  (int64, string) result
(** Verifies a peer leaf certificate against [ca], current validity window,
    RSA-SHA256 signature, and SPIFFE SAN matching [expected_lineage] (and
    [expected_node_id] when specified). Returns the authenticated peer node ID. *)
