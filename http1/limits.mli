type t =
  { max_request_line_bytes : int
  ; max_header_count : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  }

val default : t
val validate : t -> (t, string) result
val check_request_line : t -> int -> Ax_types.Error.t option
val check_header_count : t -> int -> Ax_types.Error.t option
val check_header_bytes : t -> int -> Ax_types.Error.t option

(** [check_body limits observed declared] returns [Some (Body_too_large ...)]
    when [observed > max_body_bytes]. [declared] is carried only when the
    request declared a size; it is never an inferred total. *)
val check_body : t -> int -> int option -> Ax_types.Error.t option
