type t = Context.t -> Ax_types.Response.t

val apply : t -> Context.t -> Ax_types.Response.t
(** Postcondition: the returned [Ax_types.Response.t] has a valid status
    ([100 <= Status.code status <= 599]). Paired airlock: callee asserts the
    context is valid before invocation; caller ([core` dispatch]) asserts the
    response status range before handing it to error handling/serialization. *)
