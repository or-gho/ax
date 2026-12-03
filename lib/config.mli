type t =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; tls : Ax_io.Tls.config option
  ; workers : int
  ; max_upgraded_connections : int
  ; stream_bodies : bool
  }

val default : t

(** Contract: asserts [0 <= port <= 65535] ([0] requests an ephemeral
    OS-assigned port), positive byte limits, positive timeouts,
    [idle_timeout_ms >= 0] (0 disables the keep-alive idle timeout),
    [shutdown_grace_ms >= 0], [workers >= 1], and
    [max_upgraded_connections >= 0] before server startup. *)
val validate : t -> (t, string) result

(** [true] when pull-based request body streaming is enabled
    ([Ax_io.Server.stream_bodies]); default [false]. *)
val stream_bodies : t -> bool

(** Returns [t] with pull-based request body streaming set to [b]. *)
val with_stream_bodies : bool -> t -> t
