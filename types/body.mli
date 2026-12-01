type t

val empty : t
val of_string : string -> t

(** [of_bytes b] copies [b] into an immutable body; use [of_string] when the
    payload is already a [string]. *)
val of_bytes : bytes -> t

(** Creates a single-consumer pull-stream body. The thunk is invoked
    repeatedly: [Some ""] yields without emitting bytes, [Some chunk]
    (non-empty) emits one chunk, and [None] signals EOF. *)
val of_stream : (unit -> string option) -> t

(** Adapts a standard [string Seq.t] into a pull-stream body; each element
    becomes one chunk. *)
val of_seq : string Seq.t -> t

(** [true] if [t] was created via [of_stream] or [of_seq], [false] for fixed
    bodies. *)
val is_stream : t -> bool

(** Single-consumer accessor for streaming bodies, guarded atomically so a
    stream cannot be consumed twice. [Error `Empty] for fixed empty bodies,
    [Error `Not_a_stream] for fixed non-empty bodies, [Error `Already_taken]
    when the stream was already consumed. *)
val take_stream
  :  t
  -> (unit -> string option, [ `Empty | `Already_taken | `Not_a_stream ]) result

(** Byte length of a fixed body; [0] for streams (unknown until drained). *)
val length : t -> int

(** [true] only for fixed bodies with no bytes; streams report [false] since
    they may still produce data. *)
val is_empty : t -> bool

(** [contents body] returns the buffered bytes without consuming the body —
    idempotent and safe to call any number of times. For streams it returns
    [""] without draining the pull function. *)
val contents : t -> string

(** [take body] returns the buffered bytes at most once — body reads are
    destructive/single-use by contract, so middleware cannot inspect a body
    without consuming it (use [Ax_extract.Body.raw] in handlers instead).
    Postcondition: the first successful [take] returns [Some bytes] with
    [String.length bytes = length body]; later calls return [None].
    Exception: empty bodies return [Some ""] on every call — [Body.empty] is
    a shared constant and is never marked consumed.
    Stream bodies return [None]: they have no buffered bytes and must be
    consumed via [take_stream].
    Paired airlock: callee marks the body consumed; callers must not assume
    the body remains readable after extraction or serialization. *)
val take : t -> string option

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
