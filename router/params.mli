@@ portable

type t : value mod portable

val empty : t
val of_list : (string * string) list -> (t, string) result
(** Parameter names must be unique; [of_list] rejects duplicates. *)

val get : t -> string -> string option
val to_list : t -> (string * string) list
val iter : (string -> string -> unit) -> t -> unit
val length : t -> int

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
