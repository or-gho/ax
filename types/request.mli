module Target : sig
  type t

  val make : path:string -> query:string -> t
  (** [path] is the origin-form path beginning with ["/"]; [query] excludes
      the leading ["?"]. Precondition: [String.length path > 0 && path.[0] = '/']. *)

  val path : t -> string
  val query : t -> string
  val pp : Format.formatter -> t -> unit
  val to_debug_string : t -> string
end

type t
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
