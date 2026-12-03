type config =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; shutdown_timeout_ms : int
  ; tls : Tls.config option
  ; workers : int
  ; ws_ping_interval_ms : int
  ; ws_pong_timeout_ms : int
  ; max_ws_connections : int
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

(** Cooperative WebSocket heartbeat: idle upgraded connections receive a
    Ping frame every [ws_ping_interval_ms] (default 30_000; [0] disables
    pings). A connection that sends no bytes within [ws_pong_timeout_ms]
    (default 10_000) of its last Ping is evicted with a 1001 Going Away
    close. *)
val ws_ping_interval_ms : config -> int

(** See [ws_ping_interval_ms]. *)
val ws_pong_timeout_ms : config -> int

(** Returns [config] with the heartbeat ping interval set to [ms]. *)
val with_ws_ping_interval_ms : int -> config -> config

(** Returns [config] with the pong timeout set to [ms]. *)
val with_ws_pong_timeout_ms : int -> config -> config

(** Maximum concurrent upgraded (WebSocket) connections across all
    workers (default 10_000); excess upgrades are refused with
    503 Service Unavailable. Upgraded sockets are multiplexed on each
    worker's [Poller] — no per-socket Domain is spawned. *)
val max_ws_connections : config -> int

(** Returns [config] with the upgraded-connection cap set to [n]. *)
val with_max_ws_connections : int -> config -> config

(** Deprecated alias for [max_ws_connections], kept for source
    compatibility. The effective upgrade cap is
    [min max_ws_connections max_upgraded_connections]; the default is
    [max_int] so [max_ws_connections] alone applies unless this field is
    set. *)
val max_upgraded_connections : config -> int

(** Returns [config] with the deprecated upgrade cap alias set to [n]. *)
val with_max_upgraded_connections : int -> config -> config

(** Maximum time workers spend draining in-flight requests and upgraded
    sockets during shutdown, in milliseconds (default [5_000], [>= 0]).
    The effective drain bound is [min shutdown_grace_ms
    shutdown_timeout_ms]; [shutdown_grace_ms] is deprecated — prefer
    [with_shutdown_timeout_ms], which keeps both fields consistent. *)
val shutdown_timeout_ms : config -> int

(** Returns [config] with the shutdown drain timeout set to [n]
    milliseconds; also raises [shutdown_grace_ms] to at least [n] so the
    effective bound is exactly [n]. *)
val with_shutdown_timeout_ms : int -> config -> config

(** Alias for [default]; the production-safe preset (16 KiB headers,
    10 MiB bodies, 5 s read/write, 60 s keep-alive idle, 10 s shutdown
    grace, ephemeral-aware port 8080). *)
val default_config : config

(** Precondition for [serve]: [validate config] is [Ok].
    Postcondition: [0 <= port <= 65535] ([0] requests an ephemeral
    OS-assigned port), positive byte limits, positive timeouts,
    [idle_timeout_ms >= 0] (0 disables the keep-alive idle timeout),
    [shutdown_grace_ms >= 0], [shutdown_timeout_ms >= 0], [workers >= 1],
    [ws_ping_interval_ms >= 0] (0 disables pings),
    [ws_pong_timeout_ms > 0], [max_ws_connections >= 0], and
    [max_upgraded_connections >= 0] (both 0 disables protocol upgrades —
    every [101] response is refused with 503; the effective cap is the
    minimum of the two). Responses carrying an upgrade handler are
    flushed, then
    the fd is multiplexed on the worker's [Poller] by the upgrade
    reactor (effect-suspended handler continuations — zero extra
    Domains); excess upgrades receive 503 instead of 101. *)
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
    immediately closes idle connections, signals the upgrade reactor to send
    WebSocket [1001 Going Away] close frames, keeps servicing in-flight
    requests and draining upgraded sockets until they finish or the drain
    budget ([min shutdown_grace_ms shutdown_timeout_ms]) elapses, then
    force-closes the rest and returns — no fd leaks, no unhandled
    exceptions.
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

(** Cooperative shutdown driven by an [Atomic.t] stop flag: once [stop]
    becomes [true], the shutdown monitor wakes every worker [Poller] so
    blocked [Poller.wait] calls return immediately, listeners stop
    accepting, idle keep-alive connections close, in-flight requests drain,
    upgraded sockets receive a 1001 Going Away close, and remaining
    stragglers are force-closed after [shutdown_timeout_ms]. Returns [Ok ()]
    on orderly shutdown. *)
val run_until
  :  ?shutdown:(unit -> bool)
  -> stop:bool Atomic.t
  -> config
  -> Ax_core.App.t
  -> (unit, Ax_types.Error.t) result
