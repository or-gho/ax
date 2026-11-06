type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Keep_alive
  | Closing
  | Closed

type t

val create : ?limits:Http1.Limits.t -> Core.App.t -> t
(** Creates a sequential request/response state machine for one connection.
    The machine owns no socket: callers shuttle bytes via [feed]/[read_out].
    Phase 1 keeps alive HTTP/1.1 connections unless [Connection: close] is
    sent; pipelined bytes are buffered and answered in order. *)

val state : t -> state
val error : t -> Ax_types.Error.t option
(** First terminal error encountered (parse or I/O framing failure). *)

val feed : t -> bytes -> off:int -> len:int -> unit
(** Feeds raw socket bytes. Parses incrementally via [Http1.Request_parser];
    each completed [Request.t] is dispatched exactly once through
    [Core.App.handle], serialized via [Http1.Response_serializer], and
    appended to the output buffer. A parse [Error] produces one
    [400 Bad Request] response and moves to [Closing].
    Paired airlock: callee asserts slice bounds; leftover pipelined bytes are
    retained for the next request, never dropped. *)

val readable : t -> int
(** Output bytes pending for the socket. *)

val read_out : t -> bytes -> off:int -> len:int -> int
(** Copies up to [len] output bytes into [buf[off..)] and consumes them.
    When the output drains, the state advances [Writing -> Keep_alive] or
    [Writing -> Closing -> Closed] per the keep-alive decision.
    Same slice-bounds airlock as [Buffers.write]. *)

val close : t -> unit
(** Releases buffers and moves to [Closed]; idempotent. *)
