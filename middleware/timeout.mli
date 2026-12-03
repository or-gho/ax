(** Cooperative request deadline and timeout guard middleware.

    Attaches an absolute monotonic deadline (in milliseconds) to
    {!Ax_core.Context.t} via {!deadline_ms} / {!remaining_ms} and converts
    responses exceeding [timeout_ms] (or raising {!Timed_out}) into
    [504 Gateway Timeout]. *)

(** Raised by {!check} when the current request's deadline has expired. *)
exception Timed_out

(** Construct a timeout middleware with budget [timeout_ms] (must be [> 0]).
    - Records [deadline_ms = now_ms () + timeout_ms] in [Context.t] (preserving
      an earlier outer deadline if nested).
    - Catches {!Timed_out} raised by downstream handlers and returns [on_reject].
    - Checks [now_ms () > deadline_ms] after [next] returns; if exceeded,
      returns [on_reject].
    @param now_ms Clock in milliseconds (default uses [Unix.gettimeofday ()]).
    @param on_reject Custom timeout response handler (default returns
      [504 Gateway Timeout] with [Content-Type: text/plain; charset=utf-8] and
      body ["Gateway Timeout"]).
    @raise Invalid_argument if [timeout_ms <= 0]. *)
val make
  :  ?now_ms:(unit -> int64)
  -> ?on_reject:(Ax_core.Context.t -> Ax_types.Response.t)
  -> int
  -> Ax_core.Middleware.t

(** Return the request's absolute deadline in milliseconds if active on [ctx]. *)
val deadline_ms : Ax_core.Context.t -> int64 option

(** Return remaining budget in milliseconds ([deadline - now_ms ()], clamped at
    [0L]) if active on [ctx]. *)
val remaining_ms : ?now_ms:(unit -> int64) -> Ax_core.Context.t -> int64 option

(** Raise {!Timed_out} if active on [ctx] and [now_ms () > deadline]. No-op if unset. *)
val check : ?now_ms:(unit -> int64) -> Ax_core.Context.t -> unit
