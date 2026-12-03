# `ws/` Box

**Purpose:** RFC 6455 WebSocket support — handshake validation, wire frame
codec, and a transport-agnostic session API — so `core/` handlers can
upgrade HTTP requests into bidirectional message streams.

**Owns:**
`Handshake` (SHA-1 + Base64 + RFC 6455 §4.2 validation), `Frame`
(server-side encoder + deterministic masked client-frame test helper),
`Decoder` (incremental, masking-required, fragmentation + UTF-8 aware),
`Conn` (send/recv session over an abstract transport), `Upgrade`
(`Request.t -> Response.t` route helper).

**Does not do:**
Sockets, polling, or HTTP parsing — those live in `io/`/`http1/`. `ws/`
depends only on `ax.types` and `Stdlib`.

**Depends on:** `types/` (`Request`, `Response`, `Status`, `Headers`,
`Body`, `Method`, `Version`, `Error`)

**Depended on by:** `lib/` (`ax`), re-exported as `Ax.Ws`

**Invariants:**
- Server-encoded frames never carry the MASK bit; the decoder requires
  masked client frames by default (`~require_mask:true`).
- `Decoder.feed` rejects RSV bits, reserved opcodes, non-minimal lengths,
  oversized control frames, interleaved data frames mid-fragmentation,
  orphan continuations, and invalid UTF-8 — each mapped to the RFC 6455
  close code (`1002`/`1007`/`1009`).
- `Conn.recv` auto-replies `Pong` to `Ping`, echoes `Close` once, then
  returns `None` on EOF/close/shutdown.
- `Response.with_upgrade` hands an `upgrade_transport` to `io/` only
  after the `101` head is fully flushed; buffered pipelined bytes are
  drained into the transport before socket reads.

## Example

```ocaml
open Ax

let app =
  App.create ()
  |> App.get "/ws" (fun ctx ->
       Ws.upgrade
         (fun ws ->
            let rec loop () =
              match Ws.recv ws with
              | Some (Ws.Message (Ws.Text msg)) ->
                ignore (Ws.send_text ("echo: " ^ msg) ws);
                loop ()
              | Some _ -> loop ()
              | None -> ()
            in
            loop ())
         (Context.request ctx))

let () =
  ignore app
```

## Frame codec

```ocaml
open Ax

let () =
  (* Server frames are unmasked. *)
  let frame = Ws.Frame.encode_text "hello" in
  assert (Char.code frame.[1] land 0x80 = 0);
  (* Deterministic masked client frame for decoder tests. *)
  let client =
    Ws.Frame.encode_masked_client_frame ~opcode:1 ~fin:true ~payload:"hi" ()
  in
  let d = Ws.Decoder.create () in
  let b = Bytes.of_string client in
  match Ws.Decoder.feed d b ~off:0 ~len:(Bytes.length b) with
  | Ok [ Ws.Message (Ws.Text "hi") ] -> ()
  | _ -> failwith "decode failed"
```

## Handshake

```ocaml
open Ax

let () =
  (* RFC 6455 §1.3 known-answer vector. *)
  assert
    (Ws.Handshake.accept_key "dGhlIHNhbXBsZSBub25jZQ=="
    = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=");
  let req =
    Request.get "/ws"
      ~headers:
        (Headers.of_list_exn
           [ ("host", "localhost")
           ; ("upgrade", "websocket")
           ; ("connection", "Upgrade")
           ; ("sec-websocket-version", "13")
           ; ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==")
           ])
  in
  match Ws.Handshake.validate req with
  | Ws.Handshake.Accept accept -> assert (accept <> "")
  | _ -> failwith "handshake rejected"
```

## Server wiring

`Ws.upgrade` attaches the handler to the response; `Ax.Server` flushes
the `101`, removes the fd from the HTTP connection's request path, and
hands the socket to the worker domain's `Ws_reactor`. The reactor
multiplexes every upgraded connection on the worker's existing
`Ax_io.Poller` — no extra OS domains — so thousands of WebSockets share
one event loop. Handler `Conn.t -> unit` loops run unchanged: each
`Conn.recv` suspends on an OCaml 5 effect until the poller reports the
socket readable. Admission is bounded by
`Config.max_ws_connections` (default 10,000 — excess upgrades get
`503`); `max_upgraded_connections` remains as a deprecated alias whose
effective cap is the minimum of the two.

Each entry owns an incremental inbound buffer and a non-blocking
outbound queue; `Poller` write interest is enabled only while the queue
is non-empty, so a slow receiver stalls only its own connection. A
cooperative heartbeat sends `Ping` every `ws_ping_interval_ms` (default
30,000; `0` disables) and evicts peers silent for
`ws_pong_timeout_ms` (default 10,000) with a `1001 Going Away` close.
On `~shutdown`, transports report a graceful shutdown so `recv` returns
`None` after sending `Close 1001`.
