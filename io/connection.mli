type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Streaming
  | Keep_alive
  | Closing
  | Closed

(** [Streaming] means a streaming response body is being pulled incrementally:
    headers are already in the output buffer and chunks are framed
    ([`Chunked]) or raw close-delimited ([`Close_delimited]) as
    [Ax_http1.Response_serializer.serialize_stream_headers] decided. *)

type t

(** Creates a sequential request/response state machine for one connection.
    The machine owns no socket: callers shuttle bytes via [feed]/[read_out].
    Phase 1 keeps alive HTTP/1.1 connections unless [Connection: close] is
    sent; pipelined bytes are buffered and answered in order.
    Streaming responses ([Ax_types.Body.is_stream]) are pumped lazily whenever
    the output buffer has headroom — both right after dispatch and inside
    [read_out] as the socket drains. *)
val create : ?limits:Ax_http1.Limits.t -> Ax_core.App.t -> t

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

(** Releases buffers and moves to [Closed]; idempotent. *)
val close : t -> unit
