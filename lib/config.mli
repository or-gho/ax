type t =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; shutdown_timeout_ms : int
  ; tls : Ax_io.Tls.config option
  ; workers : int
  ; ws_ping_interval_ms : int
  ; ws_pong_timeout_ms : int
  ; max_ws_connections : int
  ; max_upgraded_connections : int
  ; stream_bodies : bool
  }

val default : t

(** Contract: asserts [0 <= port <= 65535] ([0] requests an ephemeral
    OS-assigned port), positive byte limits, positive timeouts,
    [idle_timeout_ms >= 0] (0 disables the keep-alive idle timeout),
    [shutdown_grace_ms >= 0], [shutdown_timeout_ms >= 0], [workers >= 1],
    [ws_ping_interval_ms >= 0] (0 disables pings),
    [ws_pong_timeout_ms > 0], [max_ws_connections >= 0], and
    [max_upgraded_connections >= 0] (both 0 disables upgrades) before
    server startup. *)
val validate : t -> (t, string) result

(** Maximum drain budget in milliseconds after shutdown begins
    (default [max_int] — unbounded — so [shutdown_grace_ms] controls the
    budget unless this is set explicitly; 0 force-closes immediately).
    The effective budget is the minimum of this and
    [shutdown_grace_ms]. See [Ax_io.Server]. *)
val shutdown_timeout_ms : t -> int

(** Returns [t] with the shutdown drain budget set to [ms]. *)
val with_shutdown_timeout_ms : int -> t -> t


(** [true] when pull-based request body streaming is enabled
    ([Ax_io.Server.stream_bodies]); default [false]. *)
val stream_bodies : t -> bool

(** Returns [t] with pull-based request body streaming set to [b]. *)
val with_stream_bodies : bool -> t -> t

(** Cooperative WebSocket heartbeat: idle upgraded connections receive a
    Ping every [ws_ping_interval_ms] (default 30_000; 0 disables); a
    connection silent for [ws_pong_timeout_ms] (default 10_000) after its
    last Ping is evicted. See [Ax_io.Server]. *)
val ws_ping_interval_ms : t -> int

(** See [ws_ping_interval_ms]. *)
val ws_pong_timeout_ms : t -> int

(** Maximum concurrent upgraded connections across all workers
    (default 10_000); excess upgrades get 503. *)
val max_ws_connections : t -> int

(** Returns [t] with the heartbeat ping interval set to [ms]. *)
val with_ws_ping_interval_ms : int -> t -> t

(** Returns [t] with the pong timeout set to [ms]. *)
val with_ws_pong_timeout_ms : int -> t -> t

(** Returns [t] with the upgraded-connection cap set to [n]. *)
val with_max_ws_connections : int -> t -> t

(** Deprecated alias for [max_ws_connections], kept for source
    compatibility; the effective cap is the minimum of the two fields
    (default [max_int]). See [Ax_io.Server]. *)
val max_upgraded_connections : t -> int

(** Returns [t] with the deprecated upgrade cap alias set to [n]. *)
val with_max_upgraded_connections : int -> t -> t

