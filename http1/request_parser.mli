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
