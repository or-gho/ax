type framing =
  | Content_length of int
  | Chunked
  | None

type t

type result =
  | Need_more_bytes of t
  | Body of Ax_types.Body.t * t
  | Error of Ax_types.Error.t

val create : ?framing:framing -> ?limits:Limits.t -> unit -> t

(** Same slice bounds and consumed-byte contract as [Ax_http1.Header_parser.feed].
    Postcondition: [Body] is delivered at most once per framing stream and
    respects [Ax_types.Body.take]. *)
val feed : t -> buf:Bytes.t -> off:int -> len:int -> result * int
