(** Context key storing the active request ID for downstream handlers and
    loggers. *)
val key : string Ax_core.Context.key

(** Convenience lookup for [Context.get ctx key]. *)
val get : Ax_core.Context.t -> string option

(** Reads incoming [header] (default ["x-request-id"]) when [trust_incoming]
    (default [true]) is enabled and the value is a safe printable token
    (1..128 ASCII visible chars, no CTLs/whitespace); otherwise generates a
    fresh unique ID (domain-safe via [Atomic] counter + random salt). Stores
    it in [Context.t] under [key] and sets [header] on the outgoing
    [Response.t]. *)
val layer
  :  ?header:string
  -> ?trust_incoming:bool
  -> ?generate:(unit -> string)
  -> unit
  -> Ax_core.Middleware.t

val default : Ax_core.Middleware.t
