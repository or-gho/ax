type error =
  | Missing_field of
      { source : string
      ; name : string
      }
  | Invalid_format of
      { source : string
      ; name : string
      ; expected : string
      ; raw : string
      }
  | Body_too_large of
      { max_bytes : int
      ; actual_bytes : int
      }
  | Malformed_json of string
  | Body_consumed of { source : string }

type 'a t = Ax_core.Context.t -> ('a, error) result

val run : 'a t -> Ax_core.Context.t -> ('a, error) result
val to_string : error -> string
val pp : Format.formatter -> error -> unit
