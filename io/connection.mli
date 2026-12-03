type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Streaming
  | Keep_alive
  | Closing
  | Upgraded
  | Closed

(** [Upgraded] means the connection produced a [101 Switching Protocols]
    response whose bytes have been fully flushed; ownership of the socket
    is being handed to the response's upgrade handler outside the HTTP
    state machine. *)

(** [Streaming] means a streaming response body is being pulled incrementally:
    headers are already in the output buffer and chunks are framed
    ([`Chunked]) or raw close-delimited ([`Close_delimited]) as
    [Ax_http1.Response_serializer.serialize_stream_headers] decided. *)

type t

(** Optional admission gate for protocol upgrades (e.g. WebSocket). When
    a dispatched response carries [Response.upgrade_handler], [acquire]
    runs BEFORE the 101 is serialized: [false] replaces the response with
    [503 Service Unavailable]; [true] reserves a slot released exactly
    once — by the upgrade runner on handoff, or by [close] if the
    connection dies first. *)
type upgrade_gate =
  { acquire : unit -> bool
  ; release : unit -> unit
  }

(** Result of the socket-refill callback used by pull-based request body
    streaming ([set_body_source]): [`Ok] means fresh bytes were appended to
    the input buffer, [`Eof] a clean peer close, [`Timeout] the read
    deadline expired, [`Error] a fatal I/O failure. *)
type body_source_result =
  [ `Ok
  | `Eof
  | `Timeout
  | `Error of string
  ]

(** Creates a sequential request/response state machine for one connection.
    The machine owns no socket: callers shuttle bytes via [feed]/[read_out].
    Phase 1 keeps alive HTTP/1.1 connections unless [Connection: close] is
    sent; pipelined bytes are buffered and answered in order.
    Streaming responses ([Ax_types.Body.is_stream]) are pumped lazily whenever
    the output buffer has headroom — both right after dispatch and inside
    [read_out] as the socket drains.

    [?write_slab] supplies a shared, worker-owned serialization buffer
    (e.g. [Bytes.create 32768] per [Ax_io.Server] worker domain). When
    present, fixed-body responses are packed into it via
    [Ax_http1.Response_serializer.serialize_into] at an advancing offset,
    eliminating the per-response [Bytes.t] allocation; oversized or
    streaming responses fall back to [serialize]. The slab is single
    checkout: after every [read_out]/[out_advance], no pending slice
    aliases it — unsent remainders are copied into private bytes, so a
    partial socket write never lets one connection's bytes be overwritten
    by the next. [None] (the default) allocates nothing and always uses
    the per-response [serialize] path. *)
val create
  :  ?limits:Ax_http1.Limits.t
  -> ?upgrade_gate:upgrade_gate
  -> ?write_slab:bytes
  -> ?stream_bodies:bool
  -> Ax_core.App.t
  -> t

(** Installs the socket-refill callback used when [?stream_bodies] request
    streaming is enabled: pull-based body reads drain the input buffer and
    invoke this callback (which appends socket bytes to it) only when the
    incremental decoder needs more wire data. No-op semantics when the
    callback returns [`Eof]/[`Timeout]/[`Error]. *)
val set_body_source : t -> (unit -> body_source_result) -> unit

val state : t -> state

(** [true] while a request is actively being parsed, dispatched, written, or
    streamed — states where closing would truncate work. Idle states
    ([Reading_head] with no complete request yet, [Keep_alive], [Closing],
    [Closed]) are [false]; a partially-fed head in [Reading_head] is treated
    as idle and may be cut by graceful shutdown. *)
val in_flight : t -> bool

(** First terminal error encountered (parse or I/O framing failure). *)
val error : t -> Ax_types.Error.t option

(** Feeds raw socket bytes. Parses incrementally via [Ax_http1.Request_parser];
    each completed [Request.t] is dispatched exactly once through
    [Ax_core.App.handle], serialized via [Ax_http1.Response_serializer], and
    appended to the output buffer. A parse [Error] produces one
    [400 Bad Request] response and moves to [Closing].
    During [Streaming], fed bytes are buffered for the next request and
    answered after the stream ends.
    Paired airlock: callee asserts slice bounds; leftover pipelined bytes are
    retained for the next request, never dropped. *)
val feed : t -> bytes -> off:int -> len:int -> unit

(** Output bytes pending for the socket. *)
val readable : t -> int

(** [true] while a streaming body is active, even when the output buffer is
    momentarily empty (e.g. the generator yielded [Some ""] and pumping
    paused). Callers driving [read_out] should keep servicing the connection
    so the stream can resume; [readable] alone is not sufficient. *)
val want_pump : t -> bool

(** Copies up to [len] output bytes into [buf[off..)] and consumes them.
    When the output drains, the state advances [Writing -> Keep_alive] or
    [Writing -> Closing -> Closed] per the keep-alive decision; for [Streaming]
    it first refills the output buffer from the body stream (bounded
    backpressure: pumping stops at a high-water mark so the buffer never
    overflows).
    Same slice-bounds airlock as [Buffers.write]. *)
val read_out : t -> bytes -> off:int -> len:int -> int

(** Reusable flat arrays ([data], [off], [len], count) describing up to 64
    leading pending output slices in wire order — the zero-copy view
    consumed by the vectored socket writer. The connection stays
    socket-free; the caller writes the slices (e.g. via
    [Writev.writev_arrays]) and then calls [out_advance] with the byte
    count actually written. [pending_writev] refills the arrays on every
    call; the arrays themselves are allocated once per connection. *)
type writev_view =
  { wv_d : bytes array
  ; wv_o : int array
  ; wv_l : int array
  }

val writev_view : t -> writev_view

(** Fills [writev_view t]'s arrays with the leading pending slices and
    returns the slice count (0 when nothing is pending). Allocation-free. *)
val pending_writev : t -> int

(** Advances past [n] pending output bytes without copying, triggering the
    same drain-side effects as [read_out] ([n <= readable t] precondition;
    [n = 0] is a no-op that still runs the drain check, matching [read_out]
    with a full buffer). *)
val out_advance : t -> int -> unit

(** Releases buffers and moves to [Closed]; idempotent. Releases a held
    upgrade-gate slot when the upgrade was never taken. *)
val close : t -> unit

(** [Some fn] once the connection reaches [Upgraded]: the response's
    upgrade handler plus proof that the 101 bytes are fully flushed.
    Taking clears the pending upgrade so [close] will not release the
    gate slot — ownership (and the release obligation) transfers to the
    caller. Returns [None] in every other state. *)
val take_upgrade : t -> (Ax_types.Response.upgrade_transport -> unit) option

(** Snapshot of unread input bytes still buffered after the last parsed
    request — pipelined bytes that belong to the upgraded protocol (e.g.
    a WebSocket frame sent in the same TCP segment as the Upgrade
    request). Callers must drain this into the upgrade transport BEFORE
    reading the socket. *)
val take_input : t -> bytes
