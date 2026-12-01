(** Wiring airlock: validates [config], builds [Ax_io.Server.config], and calls
    [Ax_io.Server.serve config app] as the sole server entry point.
    Postcondition: configuration errors return [Error _] before any socket is
    bound; runtime failures are mapped to strings without exposing internals. *)
val run : ?config:Config.t -> Ax_core.App.t -> (unit, string) result
