
@@ portable

module Target : sig
  type t : value mod portable

  val make : path:string -> query:string -> t
  (** [path] is the origin-form path beginning with ["/"]; [query] excludes
      the leading ["?"]. Precondition: [String.length path > 0 && path.[0] = '/']. *)

  val of_bytes : bytes -> int -> int -> int -> int -> t
  (** [of_bytes b poff plen qoff qlen] builds a target whose [path] and
      [query] are lazily materialized slices of [b] ([path = b[poff..poff+plen)]
      [query = b[qoff..qoff+qlen)]).
      Precondition: [0 <= poff], [plen > 0], [poff + plen <= 32767],
      [0 <= qoff], [qlen >= 0], [qoff + qlen <= 32767],
      [poff + plen <= Bytes.length b], [qoff + qlen <= Bytes.length b], and
      [Bytes.get b poff = '/']. Spans are stored as signed 16-bit offsets, so
      callers must use [make] when the region can exceed 32767 bytes.
      Internal airlock for [Http1.Request_parser]; users should use [make]. *)

  val path : t -> string
  val query : t -> string
  val pp : Format.formatter -> t -> unit
  val to_debug_string : t -> string
end

type t : value mod portable
(** Abstract request value. Implementations may use unboxed spans internally,
    but the public contract exposes only smart constructors and accessors. *)

val make : Method.t -> Target.t -> Version.t -> Headers.t -> Body.t -> t
val method_ : t -> Method.t
val target : t -> Target.t
val version : t -> Version.t
val headers : t -> Headers.t
val body : t -> Body.t

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
