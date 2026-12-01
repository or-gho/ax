(** Catches non-fatal exceptions raised by downstream handlers (never catching
    [Out_of_memory], [Stack_overflow], or [Sys.Break]), invokes [on_error] if
    provided, and otherwise returns a safe [500 Internal Server Error]
    plain-text response without leaking stack traces to clients. *)
val layer
  :  ?on_error:(Ax_core.Context.t -> exn -> Printexc.raw_backtrace -> Ax_types.Response.t)
  -> unit
  -> Ax_core.Middleware.t

(** Equivalent to [layer ()]. *)
val default : Ax_core.Middleware.t
