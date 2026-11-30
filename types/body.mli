
@@ portable

type t : value mod portable contended

val empty : t
val of_string : string -> t
(** [of_string s] takes ownership of the immutable [string] payload without
    copying (zero-copy entry point on OxCaml). *)
val of_bytes : string -> t
(** OxCaml zero-copy variant of [main]'s [of_bytes : bytes -> t]]: accepts a
    [string] payload directly — use [of_string] for parity with upstream. *)
val length : t -> int
val is_empty : t -> bool

val contents : t -> string
(** [contents body] returns the buffered bytes without consuming the body —
    idempotent and safe to call any number of times. Unlike [take], it does
    not mark the body consumed, so several extractors can inspect the same
    buffered payload. (Bodies are always fully buffered in memory; there is
    no streaming variant.) *)

val take : t -> string option
(** [take body] returns the buffered bytes at most once — body reads are
    destructive/single-use by contract, so middleware cannot inspect a body
    without consuming it (use [Extract.Body.raw] in handlers instead).
    Postcondition: the first successful [take] returns [Some bytes] with
    [String.length bytes = length body]; later calls return [None].
    Exception: empty bodies return [Some ""] on every call — [Body.empty] is
    a shared constant and is never marked consumed.
    Paired airlock: callee marks the body consumed; callers must not assume
    the body remains readable after extraction or serialization. *)

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
