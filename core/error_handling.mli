val not_found : unit -> Ax_types.Response.t
val method_not_allowed : Ax_types.Method.t list -> Ax_types.Response.t

(** [Ax_types.Error.Body_too_large] maps to 413; malformed requests map to 400;
    timeouts/internal failures map to 504/500 without leaking internals. *)
val of_error : Ax_types.Error.t -> Ax_types.Response.t

val of_exception : exn -> Ax_types.Response.t
