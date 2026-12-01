# `spec/` — TLA+ Formal Specifications

TLA+ models of the framework's concurrent/lifecycle behavior, checked with
TLC (`tlc2tools.jar`). Specs use only small finite constants so TLC explores
the **entire** state space exhaustively.

## `connection.tla` / `connection.cfg`

Models one `Ax_io.Connection` plus the server shutdown path from
`io/server.ml`. Wire bytes are abstracted to counts: `ReqLen` buffered bytes
constitute one complete request; each queued response is one unit of
`out_bytes`.

### Variable mapping

| TLA+ variable | `io/` counterpart | Paired `assert` airlock |
|---|---|---|
| `conn_state` | `Connection.state` (`Reading_head` … `Closed`) | Explicit state machine in `io/connection.ml`; illegal transitions impossible by construction |
| `in_bytes` | `Ax_io.Buffers` receive occupancy (`feed`) | Slice-bounds asserts on every `Buffers.write`; leftover pipelined bytes never dropped |
| `out_bytes` | `Ax_io.Buffers` send occupancy (`read_out`) | `read_out` consumes only after `Response_serializer` produced a complete `\r\n\r\n`-terminated response |
| `reqs_parsed` | Requests dispatched once through `Ax_core.App.handle` | `pump` hands each parsed `Request.t` to `App.handle` exactly once |
| `resps_sent` | Responses fully drained to the socket | `read_out` advancing `Writing → Keep_alive/Closing` only on complete drain |
| `fd_open` | `Unix.file_descr` validity | `Listener.accept` returns an owned fd; `CloseSocket` ↔ `Unix.close` |
| `shutting_down` | `Ax_io.Server` shutdown / `Listener.close` | `ServerShutdown` prevents new keep-alive loops, mirroring accept-loop teardown |
| `timed_out` | `Ax_io.Timeouts` read/write deadlines (`select` in `server.ml`) | `ReadWriteTimeout` → `Closing`, matching `handle_conn`'s timeout → close path |
| `keep_alive` | HTTP/1.1 keep-alive decision (`Connection: close`) | `FlushWrite` chooses `Keep_alive`/`Reading_head`/`Closing` exactly as `connection.ml` does |

### Action mapping

| Action | `connection.ml` / `server.ml` behavior |
|---|---|
| `ClientSendValid` | `feed` accepting bytes while `Reading_head`/`Reading_body`/`Keep_alive` |
| `ClientSendMalformed` / `BufferOverflow` | Parse `Error` → one `400 Bad Request` + `Closing`; `feed` short-write → `Internal` error + `Closing` |
| `ClientCloseEOF` | `Unix.read` returning `0` → connection loop exits → `Closing` |
| `ParseAndHandle` | `Request_parser` `Request` result → single `App.handle` dispatch → `Response_serializer` queue |
| `FlushWrite` | `read_out` draining `Writing` → `Keep_alive` (idle), `Reading_head` (pipelined `in_bytes > 0`), or `Closing` |
| `ReadWriteTimeout` | `select` deadline expiry → `Closing` |
| `ServerShutdown` | Shutdown flag blocks further keep-alive iterations |
| `CloseSocket` | `Closing → Closed`, fd closed, buffers cleared |
| `Terminated` | Stuttering at `Closed` so TLC deadlock-checking is meaningful |

### Invariants (`connection.cfg`)

- `TypeOK` — all variables inside declared bounds (buffers ≤ capacity,
  counters ≤ `MaxReqs`/`MaxReqs+1`).
- `NoFdLeakWhenClosed` — `Closed` implies `~fd_open` and empty buffers;
  mirrors the fd-leak guard added to `server.ml`'s `handle_conn`.
- `NoResponseWithoutRequest` — `resps_sent <= reqs_parsed + 1`: at most one
  `400` error response per connection, never duplicates; enforced by the
  `out_bytes = 0` guards on the two error actions plus `keep_alive' = FALSE`.
- `ClosedIsTerminal` — state-level record of terminality; every action that
  mutates `reqs_parsed`/`resps_sent`/`fd_open` requires `fd_open` or a
  non-`Closed` state, so only `Terminated` stuttering remains at `Closed`.

### Liveness

`EventuallyCloses` under `WF_vars(Next)`: once `Closing`, `shutting_down`,
or `timed_out` holds, the machine reaches `Closed`. Bounded buffers
(`MaxInBuf`, `MaxOutBuf`) guarantee progress — the client cannot withhold
completion forever without triggering parse, overflow, EOF, or timeout.

## Running TLC

TLC is not vendored. With Nix (`tlaplus` package provides `tlc`):

```sh
nix shell nixpkgs#tlaplus -c tlc spec/connection.tla -config spec/connection.cfg
```

Or with a standalone `tla2tools.jar`:

```sh
java -cp /path/to/tla2tools.jar tlc2.TLC spec/connection.tla -config spec/connection.cfg
```

**Verified result** (TLC2 2.19, tlaplus 1.7.4): `0 errors` —
417 states generated, **203 distinct states**, search depth 18,
temporal properties (incl. `EventuallyCloses` under `WF_vars(Next)`)
checked over the complete state space. The bounded constants
(`MaxInBuf = MaxOutBuf = MaxReqs = 3`, `ReqLen = 2`) keep the reachable
state space small enough for exhaustive checking in under a second.
