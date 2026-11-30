type t

val create : unit -> t
(** [t] is fully immutable: every registration returns an updated [t] and
    the route table is a persistent [Router.Radix.t] snapshot shared safely
    across worker domains. *)

val use : Middleware.t -> t -> t
val get : string -> Handler.t -> t -> t
val post : string -> Handler.t -> t -> t
val put : string -> Handler.t -> t -> t
val delete : string -> Handler.t -> t -> t
val patch : string -> Handler.t -> t -> t
val head : string -> Handler.t -> t -> t
val options : string -> Handler.t -> t -> t
val route : Ax_types.Method.t -> string -> Handler.t -> t -> t
(** Builders are [t]-last so apps compose with [|>]:
    [App.create () |> App.get "/" h |> App.use mw]. *)

val handle : t -> Ax_types.Request.t -> Ax_types.Response.t
(** Dispatch airlock:
    Precondition: a [Context.t] can be constructed from [req] and router params.
    Postcondition: always returns one [Ax_types.Response.t] with status in
    [100..599], converting router misses and unhandled exceptions through
    [Error_handling]. Paired airlock: callee asserts the response invariant;
    caller ([io` connection]) asserts exactly one response is produced per
    request. *)
