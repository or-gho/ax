type t

(** Readiness event flag bits returned by [event_flags]. *)
val flag_read : int

val flag_write : int
val flag_error : int
val flag_hup : int

(** Backend selector for [create]. [Auto] picks epoll on Linux, kqueue
    on macOS/BSD, and poll elsewhere; [Epoll]/[Kqueue]/[Poll] force a
    backend and fail explicitly when unsupported on this platform. *)
type backend =
  | Epoll
  | Kqueue
  | Poll
  | Auto

(** Creates a poller. [max_events] bounds the number of ready events a
    single [wait] reports (0 < [max_events] <= 1_000_000); additional
    ready descriptors are reported by subsequent level-triggered waits.
    Opens the backend control descriptor, allocates the C event buffer,
    and registers a non-blocking CLOEXEC wakeup descriptor at reserved
    id [-1]. Raises [Failure] when a forced backend is unsupported and
    [Invalid_argument] on bad arguments or a malformed [AX_POLLER]
    environment value. Backend selection: explicit [?backend] wins,
    else [AX_POLLER] = "epoll"|"kqueue"|"poll", else [Auto]. *)
val create : ?backend:backend -> unit -> max_events:int -> t

(** Registers [fd] under user id [id] ([id] >= 0; -1 is reserved for the
    wakeup descriptor). [read]/[write] select level-triggered
    interest. Add-or-update semantics: re-adding an [fd] replaces its
    id and mask. Must be called before the fd is closed; the caller
    owns fd lifetime. *)
val add : t -> Unix.file_descr -> id:int -> read:bool -> write:bool -> unit

(** Updates the interest mask of a registered [fd]; equivalent to
    [add] with a new mask (upsert semantics). *)
val modify : t -> Unix.file_descr -> id:int -> read:bool -> write:bool -> unit

(** Removes [fd]'s registration. Tolerates fds already closed or never
    registered. Must be called before closing the fd so a recycled
    descriptor number cannot inherit stale interest. *)
val remove : t -> Unix.file_descr -> unit

(** Blocks until at least one registered fd is ready or [timeout_ms]
    elapses; [timeout_ms] = -1 waits indefinitely, 0 polls. Returns the
    number of ready user events written to the internal buffer
    (0 <= n <= [max_events]); wakeup-descriptor events are drained
    internally and never reported. Raises [Unix.Unix_error] on syscall
    failure; retries on [EINTR]. Single-domain use only. *)
val wait : t -> timeout_ms:int -> int

(** Returns the user id of ready event [i] from the last [wait]
    (0 <= i < n). [@@noalloc]: precondition [0 <= i < n]. *)
val event_id : t -> int -> int

(** Returns the flag bitmask ([flag_read]/[flag_write]/[flag_error]/
    [flag_hup]) of ready event [i] from the last [wait].
    [@@noalloc]: precondition [0 <= i < n]. *)
val event_flags : t -> int -> int

(** Writes to the wakeup descriptor, interrupting a [wait] blocked in
    any domain. Idempotent and safe on a closed poller; may be called
    concurrently with [wait] but not with [add]/[modify]/[remove]. *)
val wakeup : t -> unit

(** Closes the backend descriptor, wakeup descriptor, and frees the C
    event buffer. Idempotent. *)
val close : t -> unit

(** Name of the compiled/selected backend: "epoll", "kqueue", or
    "poll". *)
val backend_name : t -> string

(** Numeric value of a [Unix.file_descr] (descriptor number). Useful
    when ids are keyed by descriptor. *)
val descr_of_fd : Unix.file_descr -> int
