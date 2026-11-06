type t = Handler.t -> Handler.t

val identity : t

val chain : t list -> Handler.t -> Handler.t
(** [chain [m1; m2] h] runs [m1] on entry, then [m2], then [h], and unwinds
    [m2] then [m1] on exit. Registration order is outermost-first.
    Paired airlock: callee asserts the composed handler preserves the
    [Context.t -> Response.t] contract; caller asserts the same after
    composition. *)
