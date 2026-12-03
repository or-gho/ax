
@@ portable

type t

val empty : t
val of_string : string -> t
(** [of_string s] takes ownership of the immutable [string] payload without
    copying (zero-copy entry point on OxCaml). *)
val of_bytes : string -> t
(** OxCaml zero-copy variant of [main]'s [of_bytes : bytes -> t]: accepts a
    [string] payload directly — use [of_string] for parity with upstream. *)

(** {1 Pull-Based Streaming} *)

(** Construct a pull-based streaming body.
    - [pull ()] returns [Ok (Some chunk)] for the next non-empty byte chunk,
      [Ok None] on clean EOF, or [Error reason] on framing/size/I/O failure.
    - [content_length] is optional metadata (known for [Content-Length], [None]
      for chunked streams). *)
val of_stream : ?content_length:int -> (unit -> (string option, string) result) -> t

val of_seq : string Seq.t -> t
(** Adapts a standard [string Seq.t] into a pull-stream body; each element
    becomes one chunk. *)

val is_stream : t -> bool
(** [true] if [t] was created via [of_stream] or [of_seq], [false] for fixed
    bodies. *)

val take_stream
  :  t
  -> ( unit -> (string option, string) result
       , [ `Empty | `Already_taken | `Not_a_stream ] )
       result
(** Single-consumer accessor for streaming bodies, guarded atomically so a
    stream cannot be consumed twice. [Error `Empty] for fixed empty bodies,
    [Error `Not_a_stream] for fixed non-empty bodies, [Error `Already_taken]
    when the stream was already consumed. *)

(** Pull the next non-empty chunk from [t].
    - On [of_stream], invokes the underlying puller (returning [Ok None]
      persistently once EOF or an error has been reached).
    - On buffered bodies ([empty], [of_string], [of_bytes]), yields the
      full payload once (if non-empty) and [Ok None] thereafter. *)
val read_chunk : t -> (string option, string) result

(** Fold/iterate over all remaining chunks of [t] in a tail-recursive loop
    until [Ok None] or the first [Error _]. *)
val iter_chunks : (string -> unit) -> t -> (unit, string) result

(** Drain remaining chunks into a [string] up to [max_bytes].
    Aborts immediately with [Error `Too_large] as soon as cumulative bytes
    exceed [max_bytes] without pulling subsequent chunks.
    @raise Invalid_argument if [max_bytes < 0]. *)
val drain_to_string
  :  max_bytes:int
  -> t
  -> (string, [ `Too_large | `Stream_error of string ]) result

(** Byte length of a fixed body or the declared [content_length] of a
    stream; [0] when unknown (chunked). *)
val length : t -> int

val is_empty : t -> bool
(** [true] only for fixed bodies with no bytes; streams report [false] since
    they may still produce data. *)

val contents : t -> string
(** [contents body] returns the buffered bytes without consuming the body —
    idempotent and safe to call any number of times. For streams it returns
    [""] without draining the pull function. *)

val take : t -> string option
(** [take body] returns the buffered bytes at most once — body reads are
    destructive/single-use by contract, so middleware cannot inspect a body
    without consuming it (use [Ax_extract.Body.raw] in handlers instead).
    Postcondition: the first successful [take] returns [Some bytes] with
    [String.length bytes = length body]; later calls return [None].
    Exception: empty bodies return [Some ""] on every call — [Body.empty] is
    a shared constant and is never marked consumed.
    Stream bodies return [None]: they have no buffered bytes and must be
    consumed via [take_stream] or [read_chunk].
    Paired airlock: callee marks the body consumed; callers must not assume
    the body remains readable after extraction or serialization. *)

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
