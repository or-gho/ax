type config = {
  host : string;
  port : int;
  max_header_bytes : int;
  max_body_bytes : int;
  read_timeout_ms : int;
  write_timeout_ms : int;
  tls : Tls.config option;
  workers : int;
}

val default : config
val validate : config -> (config, string) result
(** Precondition for [serve]: [validate config] is [Ok].
    Postcondition: [0 <= port <= 65535] ([0] requests an ephemeral
    OS-assigned port), positive byte limits, positive timeouts,
    [workers >= 1]. *)

val spawn_workers : int -> (unit -> 'a) -> 'a array
(** Spawns [n] worker domains that each run [f], joins them all, and
    returns their results in order. Encapsulates the domain-spawn safety
    alert: callers must ensure [f] only closes over data that is safe to
    share across domains (immutable values, [Atomic.t], or domain-local
    state created inside [f]). *)

val serve : ?shutdown:(unit -> bool) -> config -> Core.App.t -> (unit, Ax_types.Error.t) result
(** Wiring airlock: validates [config], binds [workers] non-blocking
    listener sockets via SO_REUSEPORT, spawns one long-lived worker Domain
    per listener, and passes [Core.App.handle app] as the sole request
    callback. Each worker multiplexes its listener plus active connections
    through [Unix.poll], enforcing per-connection read/write deadlines.
    [shutdown] is polled each iteration; once it returns [true] no new
    connections are accepted, active connections are closed through the
    [Connection.Closed] state (Closing -> Closed, no fd leaks), and all
    worker domains are joined before [serve] returns.
    Postcondition: returns [Ok ()] only on orderly shutdown; bind failures
    return [Error (Io _)] before any socket is exposed.
    Phase 1: [tls = Some _] returns [Error (Internal _)].
    Paired airlock: callee asserts config validity and one-response-per-request;
    caller ([myframework` Server.run]) asserts configuration was validated
    before calling [serve]. *)
