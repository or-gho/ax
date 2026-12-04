(** Wiring airlock: validates [config], builds [Ax_io.Server.config], and calls
    [Ax_io.Server.serve config app] as the sole server entry point.
    Postcondition: configuration errors return [Error _] before any socket is
    bound; runtime failures are mapped to strings without exposing internals.
    [shutdown] is polled by the worker loops: once it returns [true] no new
    connections are accepted, in-flight requests drain for up to the
    minimum of the [shutdown_grace_ms] and [shutdown_timeout_ms]
    configuration fields, and idle keep-alive connections close. *)
val run_with_config
  :  ?shutdown:(unit -> bool)
  -> ?config:Config.t
  -> Ax_core.App.t
  -> (unit, string) result

(** Equivalent to [run_with_config] without a shutdown hook (runs until the
    process is signalled). *)
val run : ?config:Config.t -> Ax_core.App.t -> (unit, string) result

(** Like [run], but shutdown is driven cooperatively by [stop]: flipping the
    [Atomic.t] to [true] wakes all worker pollers, stops new accepts, closes
    idle keep-alives, drains in-flight requests and sends 1001 Going Away to
    upgraded sockets, bounded by [Config.shutdown_timeout_ms]. *)
val run_until
  :  ?shutdown:(unit -> bool)
  -> ?config:Config.t
  -> stop:bool Atomic.t
  -> Ax_core.App.t
  -> (unit, string) result
