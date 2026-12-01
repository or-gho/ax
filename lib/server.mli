(** Wiring airlock: validates [config], builds [Ax_io.Server.config], and calls
    [Ax_io.Server.serve config app] as the sole server entry point.
    Postcondition: configuration errors return [Error _] before any socket is
    bound; runtime failures are mapped to strings without exposing internals.
    [shutdown] is polled by the worker loops: once it returns [true] no new
    connections are accepted, in-flight requests drain for up to
    [Config.shutdown_grace_ms], and idle keep-alive connections close. *)
val run_with_config
  :  ?shutdown:(unit -> bool)
  -> ?config:Config.t
  -> Ax_core.App.t
  -> (unit, string) result

(** Equivalent to [run_with_config] without a shutdown hook (runs until the
    process is signalled). *)
val run : ?config:Config.t -> Ax_core.App.t -> (unit, string) result
