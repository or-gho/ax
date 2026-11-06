type t

val create : unit -> t
val run : t -> (unit, Ax_types.Error.t) result
