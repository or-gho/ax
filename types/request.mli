module Target : sig
  type t

  val make : ?query:string -> string -> t
  (** [make path] builds a target; [path] is the origin-form path beginning
      with ["/"] passed positionally, [query] excludes the leading ["?"]
      and defaults to [""].
      Precondition: [String.length path > 0 && path.[0] = '/']. *)

  val path : t -> string
  val query : t -> string
  val pp : Format.formatter -> t -> unit
  val to_debug_string : t -> string
end

type t
(** Abstract request value. *)

val make : Method.t -> Target.t -> Version.t -> Headers.t -> Body.t -> t

val get : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val post : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val put : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val delete : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val patch : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val head : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
val options : ?query:string -> ?headers:Headers.t -> ?body:Body.t -> string -> t
(** Smart constructors for in-memory requests: [Version.Http11], empty
    headers/body by default. Intended for tests and examples driving
    [Core.App.handle] directly. *)

val method_ : t -> Method.t
val target : t -> Target.t
val version : t -> Version.t
val headers : t -> Headers.t
val body : t -> Body.t

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
