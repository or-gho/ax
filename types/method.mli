
@@ portable

type t =
  | Get
  | Post
  | Put
  | Delete
  | Patch
  | Head
  | Options
  | Connect
  | Trace
  | Custom of string

val custom : string -> t
(** [custom s] builds [Custom s].
    Precondition: [s] is a non-empty HTTP token.
    Postcondition: [to_string (custom s) = s].
    Paired airlock: callee asserts token validity; caller ([http1` request parser])
    must only pass bytes that satisfied the request-line grammar. *)

val of_string : string -> t
(** [of_string s] maps canonical standard method names to their constructors
    and any other valid HTTP token to [Custom s]. Precondition: [s] is a
    non-empty HTTP token. *)

val to_string : t -> string

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
