# `io/` Box

## Purpose
Owns socket activity, connection lifetime, timeouts, buffers, and the event loop, shuttling bytes between peers and the HTTP/core interfaces.

## Owns
Listening and accepting, socket reads/writes, connection state, event-loop scheduling, buffer management, timeout enforcement, and TLS boundary/lifecycle integration when implemented.

## Does not do
HTTP parsing or serialization, HTTP-semantic decisions, routing, middleware, or user handler logic.

## Inputs and outputs
Socket byte streams → incremental `http1/` parse entry; serialized response bytes from the `http1/` serialize entry → socket writes. A completed `Request` → exactly one direct-style `core/` entry point (`Request -> Response`), with the resulting `Response` passed to the `http1/` serialize entry.

## Depends on / Depended on by
Depends on: `http1/` (one incremental parse entry and one response serialize entry), `core/` (one direct-style request-to-response entry point), and the platform/runtime socket and event facilities. Depended on by: `lib/` (`ax`), which wires `io/` to `core/`.

## Invariants
- `io/` interprets no HTTP semantics; it drives byte transfer, parser progress, and connection state only.
- `Need_more_bytes` is treated as a parser signal; `io/` supplies more bytes without deciding what the request means.
- `core/` never references `io/`, the event loop, or promises; `io/` owns suspension/resumption support for handlers.
- Each connection is still processed sequentially (keep-alive supported); concurrency comes from a fixed pool of worker domains, never per-connection `Domain.spawn`.
- Connection resources are eventually released and configured timeouts are enforced.

## Children
- `listener/` - Listening sockets and accepted connections.
- `connection/` - Per-connection lifecycle and sequential request/response state.
- `buffers/` - Byte buffers used for socket and parser transfer.
- `event_loop/` - Scheduling, readiness, and suspension/resumption of work.
- `timeouts/` - Connection and operation deadlines.
- `tls/` - TLS integration boundary; placeholder, unimplemented in Phase 1.

```ocaml
open Ax_types
open Ax_core

let headers l =
  match Headers.of_list l with Ok h -> h | Error e -> failwith e

let () =
  (* Buffers: fixed-capacity FIFO *)
  let b = Ax_io.Buffers.create 16 in
  let w = Bytes.of_string "hello" in
  assert (Ax_io.Buffers.write b w ~off:0 ~len:5 = 5);
  assert (Ax_io.Buffers.length b = 5);
  assert (Ax_io.Buffers.writable b = 11);
  let tmp = Bytes.create 8 in
  assert (Ax_io.Buffers.read b tmp ~off:0 ~len:8 = 5);
  Ax_io.Buffers.consume b 5;
  assert (Ax_io.Buffers.length b = 0);

  (* Connection: simulated request/response over byte streams *)
  let app =
    App.create ()
    |> App.get "/ping" (fun _ -> Response.make Status.ok Headers.empty (Body.of_string "pong"))
  in
  let conn = Ax_io.Connection.create app in
  let req = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string req) ~off:0 ~len:(String.length req);
  assert (Ax_io.Connection.state conn = Ax_io.Connection.Writing);
  let out = Bytes.create 4096 in
  let n = Ax_io.Connection.read_out conn out ~off:0 ~len:4096 in
  assert (n > 0);
  Ax_io.Connection.close conn
```

Streaming responses are pumped incrementally: `Connection` serializes the
headers, then pulls chunks from the `Body` stream whenever the output buffer
has headroom — inside `read_out` as the socket drains — so bodies larger than
the buffer never overflow it:

```ocaml
open Ax_types
open Ax_core

let () =
  let chunks = Queue.create () in
  List.iter (fun s -> Queue.add s chunks) [ "one"; "two"; "three" ];
  let pull () =
    if Queue.is_empty chunks then None else Some (Queue.pop chunks)
  in
  let app =
    App.create ()
    |> App.get "/events"
         (fun _ -> Response.stream ~content_type:"text/plain" pull)
  in
  let conn = Ax_io.Connection.create app in
  let req = "GET /events HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string req) ~off:0 ~len:(String.length req);
  let buf = Bytes.create 4096 in
  let total = ref 0 in
  while Ax_io.Connection.readable conn > 0 do
    total := !total + Ax_io.Connection.read_out conn buf ~off:0 ~len:4096
  done;
  assert (!total > 0);
  Ax_io.Connection.close conn
```

Request bodies can also be pulled incrementally. With
`stream_bodies` enabled (`Ax_io.Server.with_stream_bodies true`, or
`Ax_io.Connection.create ~stream_bodies:true`), `io/` parses headers
only, then feeds socket bytes into `http1/`'s incremental body decoder
(`Content-Length` and `Transfer-Encoding: chunked`) on demand as the
handler calls `Body.read_chunk` / `iter_chunks` / `drain_to_string`.
`Config.max_body_bytes` is enforced per pulled chunk, `EAGAIN` waits on
the `Poller` with the read timeout, and a handler that returns before
draining EOF forces `Connection: close` so unread upload bytes cannot
corrupt the next keep-alive request. The default `stream_bodies = false`
keeps the fully-buffered fast path:

```ocaml
open Ax_types
open Ax_core

let () =
  let config =
    Ax_io.Server.default |> Ax_io.Server.with_stream_bodies true
  in
  assert (Ax_io.Server.stream_bodies config);
  let app =
    App.create ()
    |> App.post "/upload"
         (fun ctx ->
            let body = Request.body (Context.request ctx) in
            match Body.drain_to_string ~max_bytes:65_536 body with
            | Ok s ->
              Response.text
                ~status:Status.ok
                (Printf.sprintf "bytes=%d" (String.length s))
            | Error `Too_large ->
              Response.make Status.payload_too_large Headers.empty Body.empty
            | Error (`Stream_error _) ->
              Response.make Status.bad_request Headers.empty Body.empty)
  in
  ignore app
```

## WebSocket reactor

Upgraded (`101 Switching Protocols`) connections do not get their own
domain. `io/connection.ml` hands the upgraded socket and its
`upgrade_transport` to `Ax_io.Ws_reactor` — an internal module, one
instance per worker domain — which registers the fd on that worker's
existing `Poller` alongside ordinary HTTP connections.

Each upgraded connection keeps an incremental inbound frame buffer, a
non-blocking outbound queue, and liveness state. `Poller` write interest
is toggled only while the outbound queue is non-empty, so a slow
WebSocket receiver applies backpressure to itself rather than blocking
the worker. `Conn.t -> unit` handlers run unmodified on the worker
domain: `Conn.recv` performs an OCaml 5 effect that suspends the
handler's continuation until the poller reports the fd readable (or
`POLLRDHUP`), and the reactor resumes it — zero `Domain.spawn` per
connection, so `10,000+` concurrent WebSockets multiplex on the same
worker pool that serves HTTP.

Admission and liveness are configurable:

```ocaml
let config =
  Ax_io.Server.default
  |> Ax_io.Server.with_ws_ping_interval_ms 30_000
  |> Ax_io.Server.with_ws_pong_timeout_ms 10_000
  |> Ax_io.Server.with_max_ws_connections 10_000
in
ignore config
```

- `ws_ping_interval_ms` (default `30_000`; `0` disables): idle
  connections receive a `Ping` frame.
- `ws_pong_timeout_ms` (default `10_000`): a peer that sends no bytes
  within this window after its ping is evicted with `1001 Going Away`
  after its queued frames drain.
- `max_ws_connections` (default `10_000`): upgrades beyond the cap are
  refused with `503 Service Unavailable`; `max_upgraded_connections`
  remains as a deprecated alias and the effective cap is the minimum of
  the two.

## Decisions
- `core/` exposes exactly one direct-style entry point, `Request -> Response`; `io/` owns the event loop and installs the effect handler that suspends and resumes handlers.
- `io/` drives one incremental parse entry and one serialize entry from `http1/`; it passes bytes and parser results through without making HTTP-semantic decisions.
- `Ax_io.Server.serve` runs a fixed N-domain worker pool (`config.workers`, default `Domain.recommended_domain_count`): each worker binds its own non-blocking listener socket via `SO_REUSEPORT`/`SO_REUSEADDR` and multiplexes listener + active connections through `Ax_io.Poller` (C stubs in `poller_stubs.c`: epoll on Linux, kqueue on macOS/BSD, `poll(2)` fallback; selectable via `AX_POLLER`), eliminating `Unix.select`'s FD ceiling and the per-tick fd-array rebuild of the old `poll` loop.
- Per-connection `read_timeout_ms`/`write_timeout_ms` are enforced as deadlines in the `Poller.wait` loop; `?shutdown:(unit -> bool)` stops accepts, closes connections through `Connection.Closed` (no fd leaks), and joins all worker domains before `serve` returns `Ok`.

## Open questions
- What are the exact signatures and error outcomes of the single parse entry, serialize entry, and core entry point? Their parent specs identify the boundaries but do not define these details.
- Is pipelining supported after Phase 1, and what ordering/backpressure rules would it require?
- ~~Which runtime/socket readiness mechanism~~ Resolved: `Ax_io.Poller` per worker domain (epoll/kqueue/poll, level-triggered, zero-alloc event buffer); shutdown is the `?shutdown` flag checked each iteration plus a cross-domain `Poller.wakeup` that interrupts a blocked `wait` immediately.
- Which timeout categories and defaults are configurable, and what shared error represents timeout?
- What listener socket options are required, and how are accept failures retried or surfaced?
- What buffer sizes, growth/pooling strategy, and backpressure contract are used?
- Which keep-alive conditions and orderly-shutdown behavior govern connection closure, given only the parent specs?
- What TLS behavior and configuration are required beyond the Phase 1 placeholder?

## Alternative async runtimes

`eio` is not installed in this switch, so no `ax-eio` package is shipped.
`Ax_io.Connection`'s interface is deliberately runtime-agnostic: `feed` accepts
arbitrary byte slices and `read_out` drains serialized responses into a
caller buffer, so any readiness-based runtime can drive the same state
machine without `io/` knowing about it:

- **Eio**: wrap each accepted `Eio.Flow.two_way` in a small adapter —
  `Eio.Flow.read` into a `bytes`, `Ax_io.Connection.feed`, then loop
  `Ax_io.Connection.read_out` + `Eio.Flow.write` until `readable = 0`.
  Cancellation via `Eio.Fiber` instead of the `?shutdown` flag.
- **Miou / Picos**: identical shape — their `IO.timeout`/deadline APIs map
  directly onto `last_read`/`last_write` deadline checks already enforced
  in the `Poller` worker loop.

A future `ax-eio` package would only need to depend on `ax` + `eio` and
reuse `Ax_io.Connection` verbatim; core `ax.opam` stays dependency-free either
way.
