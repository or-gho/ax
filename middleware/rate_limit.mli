type config =
  { capacity : int
  ; refill_per_sec : int
  ; max_keys : int
  ; key : Ax_core.Context.t -> string
  ; now_ms : unit -> int64
  }

(** Defaults: [capacity = 60], [refill_per_sec = 1], [max_keys = 10_000],
    [key] = first [X-Forwarded-For] hop (trimmed) or ["global"],
    [now_ms] = wall clock in milliseconds. *)
val default_config : config

(** Token-bucket rate limiter. Each distinct [key] gets an independent
    bucket holding [capacity] tokens refilled at [refill_per_sec] tokens
    per second; state is kept in [Atomic.t] CAS cells inside the returned
    middleware instance (zero module-level mutable state, safe across
    domains). When the table holds [max_keys] buckets and a new key
    arrives, the stalest fully-refilled bucket is evicted so spoofed keys
    cannot leak memory.

    Allowed requests pass through and gain [X-RateLimit-Limit] and
    [X-RateLimit-Remaining] headers. Exhausted buckets short-circuit with
    [429 Too Many Requests], [Retry-After] (whole seconds, >= 1),
    [X-RateLimit-Limit], and [X-RateLimit-Remaining: 0] without invoking
    the inner handler.

    Contract: callee asserts [capacity > 0], [refill_per_sec > 0],
    [max_keys > 0] at construction; caller must not mutate [config] after
    [layer] returns (the record is captured, not copied). *)
val layer : ?config:config -> unit -> Ax_core.Middleware.t
