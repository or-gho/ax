type t

type result =
  | Need_more_bytes of t
  | Request of Ax_types.Request.t * t
  | Error of Ax_types.Error.t

val create : ?limits:Limits.t -> unit -> t

val reset : t -> unit
(** Restores [t] to its post-[create] state so a finished parser can be reused
    for the next request on a keep-alive connection. All accumulated state
    (partial line, header block, body reader) is dropped. *)

val feed : t -> buf:Bytes.t -> off:int -> len:int -> result * int
(** Incrementally parses one HTTP/1.x request from the slice [buf[off..off+len)].
    Preconditions: [0 <= off], [0 <= len], [off + len <= Bytes.length buf].
    Postconditions: the returned consumed count satisfies [0 <= consumed <= len];
    [Request] carries a complete [Ax_types.Request.t]; [Need_more_bytes] accepts
    all [len] bytes into parser state; [Error] is a [Ax_types.Error.t] failure.
    Paired airlock: callee asserts slice bounds on entry and consumed<=len on
    return; caller ([io` connection]) asserts the same consumed range before
    reading more bytes or dispatching to core. *)
val feed : t -> buf:Bytes.t -> off:int -> len:int -> result * int

(** {1 Streaming request bodies}

    Incremental header + body-framing decoders used by [io] when
    pull-based body streaming is enabled. They never force full-body
    buffering: headers are parsed once the "\r\n\r\n" terminator arrives
    and body bytes are decoded chunk-by-chunk on demand. *)

(** Incremental request body decoder for streaming mode. *)
type body_decoder

(** Framing mode parsed from request headers. *)
type body_framing =
  | No_body
  | Fixed_length of int
  | Chunked

(** Parse headers only from [buf] (without waiting for the body).
    Returns:
    - [{`Need_more] if ["\r\n\r\n"] has not arrived yet
    - [{`Error err] on malformed request line / headers / invalid framing
    - [{`Headers (req_without_body, framing, body_offset)}] once headers
      complete; [body_offset] is relative to [off]. *)
val parse_headers_only
  :  ?limits:Limits.t
  -> bytes
  -> off:int
  -> len:int
  -> [ `Need_more
     | `Error of Ax_types.Error.t
     | `Headers of Ax_types.Request.t * body_framing * int
     ]

(** Create an incremental decoder for [framing], enforcing [max_bytes]
    cumulatively across decoded payload bytes.
    @raise Invalid_argument if [max_bytes < 0]. *)
val create_body_decoder : max_bytes:int -> body_framing -> body_decoder

(** Feed raw wire bytes into [dec] and extract the next decoded payload
    chunk. The returned consumed count (for [`Chunk]/[`Need_more]/[`Done])
    is the number of bytes taken from the slice; [`Too_large]/[`Error]
    are terminal. *)
val feed_body
  :  body_decoder
  -> buf:bytes
  -> off:int
  -> len:int
  -> [ `Chunk of string * int
     | `Need_more of int
     | `Done of int
     | `Too_large
     | `Error of string
     ]
