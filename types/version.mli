
@@ portable

type t = Http10 | Http11

val to_string : t -> string
val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
