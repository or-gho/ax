type t

type result =
  | Need_more_bytes of t
  | Headers of Ax_types.Headers.t * t
  | Error of Ax_types.Error.t

val create : ?limits:Limits.t -> unit -> t

(** Returns the parser result and consumed byte count for slice
    [buf[off..off+len)].
    Preconditions: [0 <= off], [0 <= len], [off + len <= Bytes.length buf].
    Postconditions: [0 <= consumed <= len]; [Need_more_bytes] means all [len]
    bytes were accepted into parser state.
    Paired airlock: callee asserts slice bounds on entry and consumed<=len on
    return; caller ([io` connection]) asserts the same consumed range before
    deciding whether to read more bytes. *)
val feed : t -> buf:Bytes.t -> off:int -> len:int -> result * int
