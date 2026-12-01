type t

(** [t] is fully immutable: every registration returns an updated [t] and
    the route table is a persistent [Ax_router.Radix.t] snapshot shared safely
    across worker domains. *)
val create : unit -> t

val use : Middleware.t -> t -> t
val get : string -> Handler.t -> t -> t
val post : string -> Handler.t -> t -> t
val put : string -> Handler.t -> t -> t
val delete : string -> Handler.t -> t -> t
val patch : string -> Handler.t -> t -> t
val head : string -> Handler.t -> t -> t
val options : string -> Handler.t -> t -> t

(** Builders are [t]-last so apps compose with [|>]:
    [App.create () |> App.get "/" h |> App.use mw]. *)
val route : Ax_types.Method.t -> string -> Handler.t -> t -> t

(** [scope prefix sub app] mounts all routes from [sub] under [prefix]
    (e.g. [scope "/api/v1" api_app app]), applying [sub]'s middleware inside
    [app]'s outer middleware pipeline. [prefix] must start with ['/'] and
    must not end with ['/'] (except ["/"], which acts as identity prefix).
    Raises [Invalid_argument] if [prefix] is malformed. *)
val scope : string -> t -> t -> t

(** [merge other app] merges all routes from [other] (preserving [other]'s
    scoped middleware) into [app], wrapped by [app]'s outer middleware. *)
val merge : t -> t -> t

(** [not_found handler app] sets a custom 404 handler (still wrapped by
    [app]'s outer middleware) instead of the default empty 404 response. *)
val not_found : Handler.t -> t -> t

(** Dispatch airlock:
    Precondition: a [Context.t] can be constructed from [req] and router params.
    Postcondition: always returns one [Ax_types.Response.t] with status in
    [100..599], converting router misses and unhandled exceptions through
    [Error_handling]. Paired airlock: callee asserts the response invariant;
    caller ([io` connection]) asserts exactly one response is produced per
    request. *)
val handle : t -> Ax_types.Request.t -> Ax_types.Response.t
