(** [serialize resp] allocates a fresh [Bytes.t] containing the complete
    wire response (head plus framed body) and consumes [resp]'s single-use
    body. Prefer [serialize_into] when a reusable destination buffer is
    available. *)
val serialize : Ax_types.Response.t -> (Bytes.t, Ax_types.Error.t) result

(** [serialize_into] writes into the slice [buf[off..off+len)] and returns the
    number of bytes written. Preconditions: [0 <= off], [0 <= len],
    [off + len <= Bytes.length buf]. Postcondition: [0 <= written <= len] and,
    on success, the written region contains a complete response whose header
    block ends with ["\\r\\n\\r\\n"].
    Paired airlock: callee asserts the response satisfies framing invariants
    and the output slice bounds; caller ([io` connection]) asserts the written
    region begins with the HTTP status line before writing it to the socket. *)
val serialize_into
  :  Ax_types.Response.t
  -> buf:Bytes.t
  -> off:int
  -> len:int
  -> (int, Ax_types.Error.t) result

(** [serialized_size resp] returns the exact number of bytes [serialize]
    would emit, computed WITHOUT consuming the body and WITHOUT
    allocating — callers can pre-flight a destination buffer (e.g. a
    reusable write slab) on every response. Returns [-1] when the
    response cannot be serialized (streaming body); the caller should
    then fall back to [serialize], which surfaces the real [Error]. The
    size check inside [serialize_into] also runs before the body is
    taken, so a failed [serialize_into] leaves [serialize] viable.
    Note: single-use consumption is not observable without taking the
    body, so an already-consumed body still reports its would-be size;
    [serialize]/[serialize_into] remain authoritative and return [Error]
    in that case. *)
val serialized_size : Ax_types.Response.t -> int

(** Encodes a non-empty payload as ["<hex-len>\\r\\n<payload>\\r\\n"].
    Returns [""] if [payload = ""] — an empty string must never produce a
    chunk, since ["0\\r\\n\\n"]-style output would prematurely terminate the
    HTTP/1.1 stream. *)
val encode_chunk : string -> string

(** ["0\\r\\n\\r\\n"] — the terminating chunk of a chunked body. *)
val final_chunk : string

(** Serializes the status line and headers for a streaming response:
    - For HTTP/1.1: strips any [Content-Length] and [Transfer-Encoding],
      ensures [Transfer-Encoding: chunked] is present, and returns
      [`Chunked].
    - For HTTP/1.0 (RFC 9112 forbids chunked encoding on HTTP/1.0): omits
      [Transfer-Encoding: chunked], forces [Connection: close], and returns
      [`Close_delimited] — the body is delimited by connection close.
    - For statuses that forbid a body (1xx, 204, 304): all framing headers
      are stripped and [`Close_delimited] is returned as a sentinel — callers
      must not emit body bytes for these statuses.
    The returned string is a complete header block ending with ["\\r\\n\\r\\n"]. *)
val serialize_stream_headers
  :  Ax_types.Response.t
  -> string * [ `Chunked | `Close_delimited ]
