type t

val create : ?router:(module Router.S) -> unit -> t
(** [t] is fully immutable: every registration returns an updated [t] and
    the route table is a persistent [Router.Radix.t] snapshot shared safely
    across worker domains. [~router] is accepted for compatibility but
    dispatch always uses the radix trie. *)

val use : t -> Middleware.t -> t
val get : t -> string -> Handler.t -> t
val post : t -> string -> Handler.t -> t
val put : t -> string -> Handler.t -> t
val delete : t -> string -> Handler.t -> t
val route : t -> Ax_types.Method.t -> string -> Handler.t -> t

val handle : t -> Ax_types.Request.t -> Ax_types.Response.t
(** Dispatch airlock:
    Precondition: a [Context.t] can be constructed from [req] and router params.
    Postcondition: always returns one [Ax_types.Response.t] with status in
    [100..599], converting router misses and unhandled exceptions through
    [Error_handling]. Paired airlock: callee asserts the response invariant;
    caller ([io` connection]) asserts exactly one response is produced per
    request. *)
