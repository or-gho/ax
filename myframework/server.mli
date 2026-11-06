val run : ?config:Config.t -> Core.App.t -> (unit, string) result
(** Wiring airlock: validates [config], builds [Io.Server.config], and calls
    [Io.Server.serve config app] as the sole server entry point.
    Postcondition: configuration errors return [Error _] before any socket is
    bound; runtime failures are mapped to strings without exposing internals. *)
