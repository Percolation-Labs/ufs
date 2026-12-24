# Production OIDC/JWKS Auth, Live Revocation, and Raft Peer mTLS

**Status:** shipped in pure OCaml 5 stdlib (zero new opam/Cargo deps):
- **Shared RSA/DER/PEM primitive:** `lib/crypto_rsa.{mli,ml}` (Montgomery modular exponentiation, RFC 8017 RSASSA-PKCS1-v1_5 SHA-256, strict ASN.1 DER & PEM).
- **OIDC/JWKS (`RS256`), live revocation & `author`-to-`sub` binding:** `lib/grant_jwks.{mli,ml}`, `lib/grant_revocation.{mli,ml}`, wired into `Grant_auth.oidc_jwks_config`, `Http_write`, and `recollectd` (`--auth-mode oidc-jwks`, `--auth-jwks-url`, `--auth-revocation-url`, `--auth-bind-author`).
- **In-binary Raft peer mutual X.509 mTLS + SPIFFE SAN validation + forward-secret encrypted framing:** `lib/raft_x509.{mli,ml}`, `lib/raft_peer_sec.{mli,ml}`, wired into `Raft_transport`, `Raft_node`, and `recollectd` (`--raft-tls-ca`, `--raft-tls-cert`, `--raft-tls-key`).
- **Verified by:** `test/test_oidc_revocation.ml`, `test/test_raft_peer_sec.ml`, and `test/test_prod_hardening_e2e.ml` (live 3-node mTLS Raft cluster + OpenSSL 2048-bit RSA/X.509 interop).

*(Client HTTP TLS termination on `:7420` continues to sit cleanly at Ingress/Envoy in Kubernetes.)*

## Problem and benefit

`recollectd` currently ships Phase 1 `--auth-mode dev-hs256` with pure-OCaml
HS256 JWT verification (`lib/grant_jwt.ml`, `lib/grant_auth.ml`) and `--admin-port`
surface separation. Multi-tenant and production Kubernetes deployments need three
additional guarantees before exposing Recollect beyond a trusted network:

1. **Asymmetric OIDC/JWKS (`RS256` / `ES256`) verification:** eliminates shared
   HMAC secrets across UF subscribers and Recollect nodes.
2. **Live grant revocation:** stops a revoked subject before its JWT `exp`
   expires, without coupling UFS storage to PostgreSQL.
3. **Transport encryption & peer identity:** TLS on client HTTP (`:7420`) and
   mTLS with X.509 SAN-to-(`lineage`, `node_id`) validation on Raft peer TCP
   (`:7520`) so a compromised pod on the cluster network cannot spoof Raft RPCs.

## Possible approach

Split the remaining security work into two independent layers:

1. **OIDC/JWKS & revocation via `Grant_auth.Custom`:**
   - Implement a small `Grant_verifier.S` adapter that caches JWKS keys by `kid`
     with bounded refresh and strict `iss`/`aud`/`at+jwt` validation.
   - Pair short-lived tokens (5 min TTL) with either a polled signed revocation
     list or an optional fail-closed UF introspection endpoint (5–15s TTL).
2. **Transport TLS / Raft peer mTLS (compare two options before committing):**
   - **Option A (infrastructure-first, zero OCaml crypto deps):** Terminate client
     HTTPS at Ingress/Envoy and enforce pod-to-pod mTLS + SPIFFE identity on
     `:7520` via Cilium WireGuard or Linkerd/Istio. Document and test a verified
     Kubernetes `NetworkPolicy` + mesh recipe.
   - **Option B (in-binary `ocaml-tls`):** Link `ocaml-tls` / `mirage-crypto`
     into `lib/` to wrap `:7420` and `:7520` sockets directly and verify
     `spiffe://recollect/cluster/<lineage>/node/<id>` SANs inside
     `lib/raft_transport.ml`.

## Costs and open questions

- **Dependency footprint:** Adding `mirage-crypto` / `ocaml-tls` / `x509` brings
  a large transitive opam tree and C/GMP build requirements into a currently
  zero-external-OCaml-dep library (`lib/`). Option A avoids that entirely for
  Kubernetes deployments but does not protect bare-metal or laptop-to-VM links.
- **Revocation consistency under partition:** If the UF grant-introspection
  service is unreachable, should data reads fail closed immediately or honor a
  bounded grace window while admin routes fail closed?
- **Key rotation & clock skew:** JWKS key rollover and `nbf`/`exp` leeway must
  never accept unpinned `alg` or `jku`/`x509` header injection.

## Revisit when

Revisit when deploying a multi-tenant Recollect cluster outside a single trusted
VPC/mesh or when UF's `test/recollect.ml` integration requires end-to-end OIDC
`RS256` verification against a 5-node Raft cluster. Ship `auth-author-sub-binding`
first (zero new dependencies). No implementation is scheduled by this proposal.
