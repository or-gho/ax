
@@ portable

type t =
  | Malformed_request of { message : string }
  | Body_too_large of
      { limit : int
      ; declared : int option
      }
  | Timeout of { message : string }
  | Io of { message : string }
  | Internal of { message : string }

val kind : t -> string
val message : t -> string
val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
