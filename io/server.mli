type config =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; tls : Tls.config option
  ; workers : int
  ; max_upgraded_connections : int
  ; stream_bodies : bool
  }

val default : config

(** [true] when pull-based request body streaming is enabled: handlers
    consume bodies incrementally via [Ax_types.Body.read_chunk] /
    [iter_chunks] / [drain_to_string] instead of receiving a fully
    buffered payload. Default [false] keeps the buffered fast path. *)
val stream_bodies : config -> bool

(** Returns [config] with pull-based request body streaming set to [b]. *)
val with_stream_bodies : bool -> config -> config

(** Alias for [default]; the production-safe preset (16 KiB headers,
    10 MiB bodies, 5 s read/write, 60 s keep-alive idle, 10 s shutdown
    grace, ephemeral-aware port 8080). *)
val default_config : config

(** Precondition for [serve]: [validate config] is [Ok].
    Postcondition: [0 <= port <= 65535] ([0] requests an ephemeral
    OS-assigned port), positive byte limits, positive timeouts,
    [idle_timeout_ms >= 0] (0 disables the keep-alive idle timeout),
    [shutdown_grace_ms >= 0], [workers >= 1], and
    [max_upgraded_connections >= 0] (0 disables protocol upgrades —
    every [101] response is refused with 503). Responses carrying an
    upgrade handler are flushed, then the fd leaves the Poller and runs
    in a dedicated Domain bounded by this cap; excess upgrades receive
    503 instead of 101. *)
val validate : config -> (config, string) result

(** Spawns [n] worker domains that each run [f], joins them all, and
    returns their results in order. Callers must ensure [f] only closes
    over data that is safe to share across domains (immutable values,
    [Atomic.t], or domain-local state created inside [f]). *)
val spawn_workers : int -> (unit -> 'a) -> 'a array

(** Disables Nagle buffering ([TCP_NODELAY]) on an accepted client
    socket; a no-op on socket types that reject the option (e.g. Unix
    domain sockets). Exposed for direct testing. *)
val configure_client_socket : Unix.file_descr -> unit

(** Wiring airlock: validates [config], binds [workers] non-blocking
    listener sockets via SO_REUSEPORT, spawns one long-lived worker Domain
    per listener, and passes [Ax_core.App.handle app] as the sole request
    callback. Each worker multiplexes its listener plus active connections
    through [Poller] (epoll/kqueue/poll readiness multiplexer), enforcing
    per-connection read/write deadlines.
    [shutdown] is polled each iteration; once it returns [true] the worker
    stops accepting (listener receive-shutdown + pending accepts discarded),
    immediately closes idle connections, keeps servicing in-flight requests
    until they finish or [shutdown_grace_ms] elapses, then closes the rest
    and returns — no fd leaks, no unhandled exceptions.
    [idle_timeout_ms] bounds how long a keep-alive connection may sit
    between requests (0 disables); [read_timeout_ms] still guards
    partial-request stalls (Slowloris).
    Postcondition: returns [Ok ()] only on orderly shutdown; bind failures
    return [Error (Io _)] before any socket is exposed.
    Phase 1: [tls = Some _] returns [Error (Internal _)].
    Paired airlock: callee asserts config validity and one-response-per-request;
    caller ([`Ax.Server.run`]) asserts configuration was validated
    before calling [serve]. *)
val serve
  :  ?shutdown:(unit -> bool)
  -> config
  -> Ax_core.App.t
  -> (unit, Ax_types.Error.t) result
