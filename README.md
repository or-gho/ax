# ax

**`v0.1.0~alpha`** — a modular OCaml web framework built as a stack of strictly isolated boxes: bytes in → `io` → `http1` → `core` → `http1` → `io` → bytes out.

`ax` builds on **both runtimes**: OCaml 5.5 (multicore domains) and OxCaml
`5.4.0-ox9` (the `oxcaml` branch) — unboxed `int16#` span-backed
request/header fields, `while`-loop byte scanners, `[@zero_alloc]` hot
paths verified by `-zero-alloc-check`, and `@@ portable` leaf contracts in
`types/`/`router/`. See `bench/README.md` for the recorded words/op wins.

## Architecture & Current Milestones

The framework is organized into layers, where each layer contains boxes that handle specific responsibilities. The agent only ever holds one level at a time, descending into a box's children only after its spec is complete.

### Level 0: The Outer Box

The framework takes bytes from a socket and user's handlers, and returns bytes to the socket. The user writes handlers, routes, and middleware. The framework owns everything between the network and those handlers.

```
bytes in → io → http1 (parse) → core (middleware → router → handler) → http1 (serialize) → io → bytes out
```

#### Boundary Rules for the Whole System
1. `http1` knows nothing about sockets or routing.
2. `core` knows nothing about sockets or wire formats.
3. `io` knows nothing about routing or middleware.
4. Only the top-level `ax` (`lib/`) library wires `io` and `core` together.

### Level 1: What Each Box Does

| Box | Does | Never does | In → Out |
|---|---|---|---|
| **`io/`** | Listens, accepts, reads and writes sockets, manages connection lifetime, timeouts and buffers, runs the event loop | Parse HTTP, route, or run user logic | socket bytes ⇄ `http1` calls; calls `core` once per request |
| **`http1/`** | Pure parsing and serialization: request line, headers, chunked and content-length bodies, response bytes | Any I/O, or any decision about what a request means | bytes → `Request.head` and body chunks; `Response` → bytes |
| **`core/`** | Defines the handler and context types, the middleware chain and dispatch; turns a request into a response | Sockets, byte parsing, or knowing which router is plugged in | `Request` → `Response` |
| **`router/`** | Maps (method, path) to a handler plus extracted path params; has an interface and one or more implementations | Running handlers or touching headers and bodies | (method, path) → (handler, params) or not-found |
| **`middleware/`** | Optional wrappers that take a handler and return a handler (cors, logger, auth); compression lives in the optional `ax-compress` package | Depending on each other, or on `io` | handler → handler |
| **`extract/`** | Typed access to request data: params, query, headers, cookies, JSON body | Routing, or writing responses | `Request` → typed value or error |
| **`ax` (`lib/`)** (top level) | The public face: re-exports the user-facing API and starts the server by connecting `io` to `core` | Any logic of its own | user config → running server |
| **`test/`, `bench/`** | Unit and end-to-end tests, benchmarks per box | Shipping with the library | n/a |

### Dependency Direction

Arrows mean "depends on":
- `types/` → nothing (stdlib only)
- `router/` → `types/`
- `core/` → `types/`, `router/` interface only
- `extract/` → `core/`, `types/`
- `middleware/` → `core/`, `types/`
- `http1/` → `types/`
- `ws/` → `types/`
- `io/` → `http1/`, `core/`, `types/`
- `lib/` (`ax`) → `io/`, `core/`, `router/`, `middleware/`, `extract/`, `types/`, `ws/`

### Shared Boundary Types

The data types that cross box edges (`Request`, `Response`, `Method`, `Headers`, `Status`) are defined in the `types/` box. Handler and context types live in `core/` because their shape depends on the handler-style decision.

### The Recursion Rule

Each box gets its own spec file with the following fixed sections:

1. **Purpose** (one sentence)
2. **Owns / Does not do**
3. **Inputs and outputs** (as types from the boundary-types box)
4. **Depends on / Depended on by**
5. **Invariants** (what must always hold)
6. **Children** (its inner boxes, one line each)
7. **Open questions**

When working on a box, the agent receives only three things:
- Its own spec
- Its parent's spec
- `types/README.md` (the boundary-types spec)

Use the fixed seven-section template: Purpose; Owns / Does not do; Inputs and outputs; Depends on / Depended on by; Invariants; Children; Open questions. Do not write code at the spec level. Record any undecidable item as an open question rather than guessing.

A box has "descended" once its Children section is filled in. Each child then gets a spec the same way, until a box is small enough that it's just a module with a signature.

### Milestone Status

| Box / Package | Status | Notes |
|---|---|---|
| `types/` | ✅ Complete | Boundary types: `Method`, `Status`, `Version`, `Headers`, `Request`, `Response`, `Body`, `Error` |
| `router/` | ✅ Complete | `Ax_router.S` contract with a persistent `Ax_router.Radix` trie used by `Ax_core.App` and a `Ax_router.Simple` linear-scan reference implementation kept outcome-identical as a `QCheck` oracle. `:param`, `*` wildcard, and 405 `Method_not_allowed` dispatch |
| `http1/` | ✅ Complete | Incremental request parser, header parser, `Content-Length` + chunked body reader, response serializer, parsing limits |
| `core/` | ✅ Complete | `Handler.t`/`Context.t`, `handler -> handler` middleware chain, route registration, dispatch, error-to-response mapping |
| `extract/` | ✅ Complete | `Params`, `Query`, `Headers`, `Cookies` (incl. `int`/`int_opt`), `Form` (`application/x-www-form-urlencoded`), bounded `Body`, injected-decoder `Json`; `let*` / `let+` / `and+` combinators |
| `middleware/` | ✅ Complete | `Cors` (preflight 204), `Logger`, `Auth.bearer`, `Recover`, `Request_id`, `Security_headers`, hardened `Static` (`serve`/`dir`: percent-decoding, traversal + symlink airlocks, MIME, strong `ETag`/`304`, single-range `206`/`416`, `max_file_bytes` guard) |
| `io/` | ✅ Complete | Listener, per-connection state machine, buffers, timeouts, keep-alive; fixed N-domain worker pool — `SO_REUSEPORT` listeners + `Ax_io.Poller` readiness multiplexer per worker (epoll on Linux, kqueue on macOS/BSD, `poll(2)` fallback), pull-based `Body.stream` request bodies, `Io.Poller`-multiplexed WebSocket reactor (effect-suspended handlers, cooperative Ping/Pong, zero per-socket domains), cooperative `?shutdown`/`run_until` drain |
| `lib/` (`ax`) | ✅ Complete | Typed `Config.t` validated before bind, `Server.run` wiring `io` → `core`, public API surface |
| `lib/ax` | ✅ Complete | `Ax` facade re-exporting the whole public API; sub-libraries namespaced as `ax.types`, `ax.router`, `ax.http1`, `ax.core`, `ax.extract`, `ax.middleware`, `ax.io` (modules `Ax_types`, `Ax_router`, …) and re-exported from `ax` via `(re_export …)` |
| `ax-compress` (optional) | ✅ Complete | Deflate response compression (`camlzip`); isolated so core `ax` stays dependency-free |
| `ax-yojson` (optional) | ✅ Complete | `Yojson` body extractor + `Response.json`; `Yojson.Safe.t` never appears in core `ax` |
| `ax-crypto` (optional) | ✅ Complete | HMAC-SHA256 signed cookies, `Ax_crypto.Session` stateless signed-cookie sessions, double-submit CSRF middleware |
| `ws/` | ✅ Complete | RFC 6455 WebSocket: pure-OCaml SHA-1/Base64 handshake, incremental masked-frame decoder with fragmentation + UTF-8 validation, `Ax.Ws.upgrade` route helper; upgraded sockets are multiplexed on each worker's `Poller` by `Ax_io.Ws_reactor` (OCaml 5 effect continuations — no extra domains), with `ws_ping_interval_ms`/`ws_pong_timeout_ms` heartbeats and `max_ws_connections` admission cap |
| `ax-tls` (optional) | ✅ Complete | TLS termination (`tls`/`x509`/`tls.unix`) outside the core dependency cone |
| `bench/` | ✅ Complete | Dependency-free harness (`Unix.gettimeofday` + `Gc.quick_stat`): router/http1/pipeline/TCP benchmarks with ops/sec, ns/op, and words/op for OxCaml comparison — `dune build @bench` |
| `ax-rpc` (optional) | ✅ Complete | Typed, codec-agnostic RPC: `Ax_rpc.query`/`mutation` procedures with pluggable codecs, `mount` onto any `App.t` under a prefix, and an isomorphic `Ax_rpc.Client` wire encoder/decoder — no JSON dependency in core |
| `TLA+` spec | ✅ Complete | `spec/connection.tla` models `Ax_io.Connection` states, keep-alive pipelining, buffer bounds, timeouts, and shutdown; TLC-verified invariants + `EventuallyCloses` liveness — 203 distinct states, 0 errors (`spec/connection.cfg`) |
| OxCaml branch | ✅ Complete | Zero-allocation HTTP/1.1 path on `5.4.0-ox9`: `int16#` span-backed `Request`/`Headers` fields over the caller's buffer, `while`-loop byte scanners, `[@zero_alloc]` + `-zero-alloc-check default` in `types/`/`http1/`, direct-to-buffer serializer. Verified words/op: parse_get 191.36→106.00, parse_post 542.63→257.00, serialize_into 44.56→29.00 (see `bench/README.md`) |

## Feature Completeness: `ax` vs Axum, Hono, Dream, and FastAPI

| Dimension | `ax` (OCaml) | Axum (Rust) | Hono (JS/TS) | Dream (OCaml) | FastAPI (Python) |
|---|---|---|---|---|---|
| **Execution & concurrency** | OCaml 5: fixed N-domain worker pool (`config.workers`, default `Domain.recommended_domain_count`) — each worker owns a `SO_REUSEPORT` listener + `poll(2)`-multiplexed connections over non-blocking `Unix` sockets with per-connection deadlines; direct-style `Request -> Response` handlers, no `async`/`await` | Tokio async runtime: tasks per connection, `async` handlers, work-stealing scheduler | Single-threaded JS event loop; `async` handlers on Node/Bun/Deno | Lwt cooperative threads over async sockets; `Lwt` syntax in handlers | ASGI/`asyncio` event loop (or threadpool for `def` endpoints) |
| **Routing** | Static segments, `:param`, `*` wildcard, automatic 405 with `Allow`, automatic `HEAD`→`GET` fallback, `App.scope`/`App.merge` grouping, and custom `App.not_found`; persistent `Ax_router.Radix` trie behind the `Ax_router.S` contract (`Ax_router.Simple` as reference oracle) | `/:param` and `/*rest` path syntax, method routing, 405; nested `Router` composition | `:param`, `*`, and rich pattern matching; per-route and grouped middleware | Method + path routes with `Dream.param` extraction; path params via pattern matching | Decorator routes (`@app.get("/items/{id}")`) with path-param type conversion |
| **Typed extraction & validation** | `Extractor.t = Context.t -> ('a, error) result` over params, query, headers, cookies, form bodies, bounded body, injected-decoder JSON; `let*`/`let+`/`and+` composition; optional `ax-yojson` | `FromRequest`/`FromRequestParts` extractors integrated into handler signatures; serde-based deserialization | `c.req.param/query/header`, plus user-land validators (e.g. zod middleware) | `Dream.param`, `Dream.query`, body coercion helpers | Function-signature injection + Pydantic models — strongest built-in validation |
| **Middleware composition** | `handler -> handler` onion chain (`Ax_core.Middleware.chain`); shipped `Cors`, `Logger`, `Auth.bearer`, `Recover`, `Request_id`, `Security_headers`, `Static`; optional `ax-compress` deflate and `ax-crypto` CSRF/`Session` | `tower` layers and `middleware::from_fn`; rich ecosystem | `app.use()` ordered middleware chain per path/group | `Dream.middleware` list of `request -> response Lwt.t` functions | `@app.middleware("http")` decorators plus dependency injection |
| **Runtime deps & zero-alloc path** | Zero third-party runtime deps in core `ax`; slice-based `http1/` on abstract `Ax_types`, designed for an OxCaml unboxed-spans/`@ local` branch | tokio + hyper ecosystem; mature async I/O | Runs on the host JS runtime; no native deps | `lwt`, `cohttp` async stack | starlette + pydantic + anyio |
| **Verification & formal contracts** | TigerBeetle-style paired `assert` airlocks across every `.mli` seam, `mdx` executable README docs, `ppx_expect` snapshots, `QCheck` property/stateful tests, and a TLC-verified `TLA+` connection/timeout spec | Conventional unit/integration tests; no paired-contract or formal specs shipped | Conventional tests across runtimes; no formal specs | Conventional tests; no formal specs | Conventional tests + OpenAPI generation; no formal specs |

### Where `ax` Stands & What's Next

**Already matches the state of the art in ergonomics and structure:**

- Macro-free, ergonomic handlers (`fun ctx -> Response.t`) in the same spirit as Axum and Hono — no PPX, no decorator magic.
- A persistent `Ax_router.Radix` trie as the core route table (shared lock-free across worker domains), with `Ax_router.Simple` retained as the reference implementation behind the `Ax_router.S` contract and oracle-tested for outcome equivalence.
- Core ergonomics for composition: `App.scope`/`App.merge` route grouping with scoped middleware ordering, `App.not_found` custom 404 handlers inside the middleware pipeline, and automatic `HEAD`→`GET` fallback that preserves status/headers while stripping the body.
- Strict box-level dependency isolation enforced by the build (`io` never sees routing, `core` never sees wire formats).
- Zero third-party runtime dependencies in core `ax`, with optional capabilities (`compress`, `yojson`, `crypto`, `tls`) quarantined into separate opam packages — a direct path to an OxCaml zero-allocation build.
- A fixed N-domain `SO_REUSEPORT` + `poll(2)` worker pool (no per-connection `Domain.spawn`, no `select` FD ceiling) with a reproducible benchmark suite (`dune build @bench`) recording ops/sec, ns/op, and words/op — Radix routing 25–80× over `Simple`, ~1.5M parses/sec, and recorded multicore baselines for the OxCaml branch to beat.
- Verified benchmark highlights (full tables in [`bench/README.md`](bench/README.md)): **2.24M HTTP/1.1 parses/sec** on OxCaml (`http1.parse_get`, vs 1.51M on OCaml 5.5), **141K req/sec at 64 connections with 0.21 ms p50** for the OxCaml ax server in the Nix `oha` cross-framework harness, and **38.7K ops/sec** on the 4-domain `tcp.concurrent_4w` TCP loopback.
- A verification story none of the compared frameworks ship: paired `assert` airlocks, executable `mdx` docs, and property-based tests.

**Shipped since the last milestone:**

- Pull-based request body streaming: `Body.of_stream` + `Body.read_chunk` / `iter_chunks` / `drain_to_string`, enabled per-server with `Config.with_stream_bodies true` — handlers consume uploads incrementally instead of buffering them whole.
- `Ax.Test`: a stateful in-memory cookie-jar client that runs requests directly through `App.handle` — no sockets required for handler tests.
- `Ax_crypto.Session`: HMAC-signed stateless session cookies with a dirty-checked `Atomic.t` middleware (`Set-Cookie` only when the session changed).
- The `Io.Poller`-multiplexed WebSocket reactor: `Ax.Ws.upgrade` handlers (`Conn.t -> unit`) run unchanged on each worker domain via OCaml 5 effect continuations — 10,000+ concurrent sockets per worker pool with cooperative Ping/Pong heartbeats and zero extra OS domains.
- `Ax.Static.dir`: a terminal static-file handler with strict traversal/symlink airlocks, MIME detection, strong ETags (`304`), byte ranges (`206`/`416`), and a `max_file_bytes` guard.
- Graceful shutdown drain: `Server.run_until ~stop` (and `?shutdown` on `serve`) stops accepts immediately, closes idle keep-alives, sends WebSocket `1001 Going Away` close frames, and drains in-flight work up to `shutdown_timeout_ms`.

**What remains:**

- HTTP/2 and full request pipelining (HTTP/1.1 keep-alive, sequential requests, chunked streaming, pull-based bodies, SSE, and the WebSocket reactor are shipped).

## Packages

| Opam package | Provides | Core deps |
|---|---|---|
| `ax` | The facade: `Ax.App`, `Ax.Response`, `Ax.Extract`, `Ax.Middleware` helpers, `Ax.Ws`, `Ax.Config`, `Ax.Server`, `Ax.Test` | none (stdlib only) |
| `ax-rpc` | `Ax_rpc` typed RPC procedures + `mount`/`Client` | `ax` |
| `ax-yojson` | `Yojson` body extractor + `Response.json` helpers | `ax`, `yojson` |
| `ax-compress` | Deflate response compression middleware | `ax`, `camlzip` |
| `ax-crypto` | HMAC-SHA256 cookies, signed sessions, CSRF | `ax` |
| `ax-tls` | TLS termination boundary | `ax`, `tls`/`x509` |

The namespaced sub-libraries (`ax.types`, `ax.router`, `ax.http1`, `ax.core`, `ax.extract`, `ax.middleware`, `ax.io`, `ax.ws`) are also published for surgical `(libraries …)` dependency lists.

## Build & Test

`dune build @check` typechecks every box; `dune build @all @runtest` runs
the full suite (unit + `ppx_expect` + `QCheck` + `mdx` + examples).
`just gate` runs fmt + check + runtest, `just pkg <dir>` builds and tests a
single box, and `just bench` prints ops/sec, ns/op, and words/op
benchmarks.

## Quick Start

Consumers depend on the single `ax` opam package — `(libraries ax)` in `dune` is sufficient. The `Ax` module re-exports the full public surface; the namespaced sub-libraries (`ax.types`, `ax.router`, `ax.http1`, `ax.core`, `ax.extract`, `ax.middleware`, `ax.io`, exposed as modules `Ax_types`, `Ax_router`, `Ax_http1`, `Ax_core`, `Ax_extract`, `Ax_middleware`, `Ax_io`) are also public for surgical dependency lists.

```ocaml
open Ax

let () =
  let app =
    App.create ()
    |> App.use (Logger.make ~sink:print_endline ())
    |> App.use (Cors.make ())
    |> App.get "/users/:id" (fun ctx ->
        (* Combine path params and query with extractor combinators. *)
        let extract ctx =
          Ax_extract.run
            (Ax_extract.Combinators.( let* ) (Ax_extract.Params.string "id")
               (fun id ->
                 Ax_extract.Combinators.( let+ ) (Ax_extract.Query.int "page")
                   (fun page -> (id, page))))
            ctx
        in
        match extract ctx with
        | Ok (id, page) ->
          Response.text
            (Printf.sprintf "user %s page %d" id page)
        | Error _ -> Response.text ~status:Status.bad_request "bad request")
  in
  let req = Request.get "/users/42" ~query:"page=2" in
  let resp = App.handle app req in
  assert (Status.code (Response.status resp) = 200);
  let config = { Config.default with port = 0 } in
  assert (Config.validate config |> Result.is_ok)
```

### In-Memory Testing with `Ax.Test`

```ocaml
open Ax

let app =
  App.create ()
  |> App.post "/login" (fun _ ->
      Response.text "welcome"
      |> Response.with_cookie (Cookie.make_exn "session" "tok123"))
  |> App.get "/me" (fun ctx ->
      match Ax_extract.run (Ax_extract.Cookies.string "session") ctx with
      | Ok v -> Response.text ("user " ^ v)
      | Error _ -> Response.text ~status:Status.unauthorized "login required")

let client = Ax.Test.client app

let () =
  let _ = Ax.Test.post_form client "/login" [ ("user", "ada") ] in
  assert
    (Ax.Test.get client "/me" |> Response.status |> Status.code = 200);
  assert (List.length (Ax.Test.cookies client) = 1)
```

`Ax.Test.ws_connect app ~path:"/ws"` performs an in-memory RFC 6455
handshake against an upgrade route and returns a client handle
(`ws_send_text`, `ws_ping`, `ws_recv`, `ws_close`) for hub/room tests
without real sockets.

### Serving, Static Files, and Graceful Shutdown

`Ax.Server.run_until` takes a cooperative `Atomic.t` stop flag: flipping it
stops new accepts, closes idle keep-alives, sends WebSocket `1001` close
frames, and drains in-flight work up to `shutdown_timeout_ms`.

```ocaml
open Ax

let () =
  let stop = Atomic.make false in
  (* Terminal static handler: GET/HEAD only, traversal-safe, ETag + ranges.
     [dir] validates [root] eagerly — [Invalid_argument] if it is missing
     or not a directory. *)
  let _assets = Static.dir ~prefix:"/assets" "/" in
  (* Cooperative shutdown: flip [stop] to drain and return. *)
  let _run = Server.run_until ~stop in
  let config = Config.default |> Config.with_shutdown_timeout_ms 5_000 in
  assert (Config.validate config |> Result.is_ok)
```
