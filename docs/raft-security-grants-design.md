# Security Design: UF Grants Model for Distributed Recollect

This document defines the security model and grants authentication surface for
distributed Recollect (`recollectd`). Rather than inventing a second
authorization vocabulary, **Recollect adopts UF's existing grants model**
(`uf/runtime/security.ml`, `uf/runtime/auth.ml`, `uf/runtime/oidc.ml`, and
`uf/docs/access.md`) for its HTTP API, paired with transport mTLS for node-to-node
Raft replication.

---

## 1. Core Principle: Reuse UF's Authorization Equation

UF authorizes every operation through one monotonic intersection:

```text
protocol profile  ∩  exposure  ∩  signed token scopes  ∩  live subject grants
```

Recollect applies the exact same equation to every HTTP endpoint on `:7420`:

1. **Exposure levels (`Public`, `Http`, `Internal`):**
   - `Public` / `Http` endpoints serve authenticated data-plane clients (UF
     durable topic subscribers and query readers).
   - `Internal` endpoints serve cluster operators and control-plane automation
     (`/v1/raft/*`, `/v1/otel/*`).
   - Like `Security.restrict` in UF, a stricter deployment rule can only narrow
     exposure or add required grants—never widen them.
2. **Signed credentials (`Authorization: Bearer <jwt>`):**
   - Verified with the same OIDC/JWKS (`RS256`, `at+jwt` / `application/at+jwt`,
     pinned `iss`, `aud`, `exp`, `nbf`, `sub`, `scope_claim`) or local dev
     `HS256` (`UF_SECRET`) rules implemented in `uf/runtime/auth.ml` and
     `uf/runtime/oidc.ml`.
   - **Fail closed:** invalid, expired, or missing tokens return `401` (never
     falling back to anonymous access), and valid tokens lacking a required
     grant return `403`.
3. **Live subject grants & revocation:**
   - Signed token scopes establish what the caller was issued; live grants
     establish what the subject is still permitted to do right now.
   - Revoking a grant immediately stops subsequent appends, reads, and admin
     actions without waiting for token expiry.

---

## 2. Grant Taxonomy Mapped to Recollect Endpoints

Every grant uses UF's single-token, non-whitespace naming convention
(`Security.valid`):

| Surface | Endpoint(s) | Exposure | Required Grant(s) | Notes |
| --- | --- | --- | --- | --- |
| Probes & UI shell | `GET /health`, `GET /ready`, `GET /` | `Public` (status / static HTML shell only) | *(none — zero record data)* | K8s probes and the static Live Bitemporal Console shell (console API calls send `Authorization: Bearer`). |
| Data write | `POST /v1/append`, `POST /v1/append-batch`, `POST /v1/vectors` | `Http` | `recollect:write` (+ optional `recollect:stream:<name>`) | Matches UF `Recollect.record` sending `UF_RECOLLECT_TOKEN` and off-Raft `/v1/replay` embedder workers. |
| Data read | `GET /v1/entity`, `/v1/keys`, `/v1/catalog`, `/v1/index`, `/v1/vectors`, `/v1/graph`, `/v1/history`, `/v1/reconstruct`, `/v1/replay`, `/v1/checkpoints`; `POST /v1/index/search`, `/v1/graph/expand` | `Http` | `recollect:read` (+ optional `recollect:stream:<name>`) | Linearizable by default; `?stale=true` requires no extra grant. |
| Checkpoint write | `POST /v1/checkpoint` | `Http` | `recollect:write`, `recollect:checkpoint` | Persists materialized checkpoint snapshots. |
| Chain verify | `GET /v1/verify` | `Internal` | `recollect:verify` | Full disk verification; can be I/O-intensive. |
| OTel inspection | `GET /v1/otel/metrics`, `GET /v1/otel/traces` | `Internal` | `recollect:otel:read` | Pushed OTLP export uses its own collector credentials. |
| Raft status | `GET /v1/raft/status` | `Internal` | `recollect:admin:read` | Exposes topology, WAL indices, peer hosts, active faults. |
| Leadership / Snapshots | `POST /v1/raft/transfer-leader`, `POST /v1/raft/snapshot` | `Internal` | `recollect:admin:operate` | Operational maintenance controls. |
| Membership | `POST /v1/raft/conf-change` | `Internal` | `recollect:admin:membership` | Highest-impact cluster mutation (add/remove voters). |
| Fault injection | `POST /v1/raft/faults` | `Internal` | `recollect:admin:faults` **AND** `--raft-fault-api` | Double-gated: disabled (`403`) in production regardless of grants. |

### Stream & Tenant Scoping (Monotonic Restriction)

Just as UF modules layer `[@@@policy ...]` via `Security.restrict`, a
multi-tenant deployment can require both the action grant (`recollect:write`)
and a stream/namespace grant (`recollect:stream:uf.events`). A subject holding
only `recollect:write` cannot write to a stream pinned to
`recollect:stream:finance.ledger`.

---

## 3. How UF's `Recollect.record` Sink Authenticates

UF's sink adapter (`uf/runtime/recollect.ml`) **already** reads
`UF_RECOLLECT_TOKEN` and sends `Authorization: Bearer <token>` on every
`POST /v1/append` without forwarding end-user credentials:

1. Each UF durable subscription is activated under a dedicated service subject
   (e.g. `consumer` / `uf-subscription:v1:[namespace, subscription]`).
2. That service subject holds a short-lived OIDC `at+jwt` carrying
   `recollect:write` (and optional `recollect:stream:<stream>`).
3. On `POST /v1/append`, Recollect verifies the JWT signature and claims, checks
   required grants, and **binds provenance**:
   - The verified JWT `sub` is recorded or cross-checked against the declared
     `author` policy so a compromised token cannot forge an arbitrary principal.
   - If the token is revoked (`401`/`403`), UF's sink treats `4xx` as a terminal
     error and parks the subscription lane safely until an operator rotates or
     re-grants the subject.

---

## 4. Live Grant Revocation Without Coupling UFS to PostgreSQL

Recollect's storage core must stay independent of PostgreSQL, so live grant
verification works via one of two clean adapters behind a small OCaml
`Grant_verifier.S` boundary:

1. **Short-lived OIDC `at+jwt` + signed revocation list (default):**
   Tokens expire every 5 minutes, and UF pushes signed revocation events (or
   Recollect polls a lightweight `/grants/revocations` endpoint) so revoked
   `sub`/`jti` entries take effect immediately.
2. **Optional UF Grant-Table / Introspection adapter:**
   In deployments sharing UF's control plane, Recollect queries UF's grant
   introspection endpoint (cached with a short 5–15s TTL and fail-closed on
   auth outage for admin routes) to evaluate the exact live subject grants
   already stored by UF.

---

## 5. Raft Peer Transport Trust Boundary (`:7520`)

HTTP grants protect **client and operator calls (`:7420`)**. Node-to-node Raft
replication (`:7520`) is a distinct cluster-internal boundary:

- **Transport mTLS:** Every `recollectd` peer presents a cluster-CA-signed X.509
  certificate whose SAN binds its Raft `node_id` (e.g.,
  `spiffe://recollect/cluster/<lineage>/node/<id>` or StatefulSet DNS name
  `recollect-raft-<ordinal>.recollect-raft-peers...`).
- **Lineage + Node-ID verification on handshake:** Inbound peer connections
  reject certificates whose cluster `lineage` does not match `--raft-lineage`,
  and reject spoofed `from_node` frames that do not match the authenticated
  peer certificate identity.
- **Admin listener split (optional defense-in-depth):** Bind `Internal` routes
  (`/v1/raft/*`, `/v1/otel/*`) to a separate `--admin-port` (default loopback or
  separate internal ClusterIP Service) so Kubernetes `NetworkPolicy` can block
  client namespaces from even reaching Raft control routes.

---

## 6. Current Implementation & Extension Path

1. **Phase 1 — Grants Middleware, Dev HS256 & `--admin-port` (Shipped on `main`):**
   Pure-OCaml zero-dependency `lib/grant_jwt.ml` (RFC-verified SHA-256 /
   HMAC-SHA256 / Base64url / HS256 JWT matching `uf/runtime/auth.ml`) and
   `lib/grant_auth.{mli,ml}` enforce the grant table above behind
   `--auth-mode off|dev-hs256`, monotonic `--auth-stream-grant`, `--admin-port`
   / `--admin-base-port` surface separation, `recollect_raft token` / `--token`
   / `--admin-nodes` (and `RECOLLECT_TOKEN`, `UF_RECOLLECT_TOKEN`, `UF_TOKEN`),
   and adversarial break-tests in `test/test_grant_auth.ml`. OIDC `RS256` JWKS
   verification plugs directly into `Grant_auth.Custom` without changing
   `Http_server` or the grant table.

   ```sh
   export UF_SECRET='0123456789abcdef0123456789abcdef'
   dune exec bin/recollect_raft.exe -- local up --admin-base-port 8421 --auth-mode dev-hs256
   export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token \
     --sub dev-operator \
     --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read')
   dune exec bin/recollect_raft.exe -- status --token "$RECOLLECT_TOKEN"
   ```
2. **Phase 2 — OIDC `RS256` JWKS & Live Revocation:**
   Plug OIDC `RS256` JWKS + `Grant_verifier.S` live revocation into
   `Grant_auth.Custom`, and verify `UF_RECOLLECT_TOKEN` end-to-end with UF's
   `test/recollect.ml` suite against a 5-node Raft cluster.
3. **Phase 3 — Infrastructure or In-Binary TLS/mTLS:**
   Use Kubernetes service mesh / encrypted CNI (Cilium WireGuard / Linkerd) and
   encrypted volumes (EBS KMS / GCP CMEK) for most deployments, or optionally
   wrap `:7420` / `:7520` sockets with `ocaml-tls` SAN-to-`node_id` checks.
