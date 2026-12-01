(** Logs method, target, status, and latency after the inner handler returns.
    The sink must not raise; logging failures are ignored. *)
val make : ?sink:(string -> unit) -> unit -> Ax_core.Middleware.t
