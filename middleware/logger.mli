(** Logs method, target, status, and latency after the inner handler returns.
    The sink must not raise; logging failures are ignored. *)
val make : ?sink:(string -> unit) -> unit -> Ax_core.Middleware.t

(** Structured per-request telemetry record emitted after handler execution. *)
type entry =
  { method_ : Ax_types.Method.t
  ; path : string
  ; status : int
  ; duration_us : int
  ; request_id : string option
  ; response_bytes : int option
  }

(** Formats [entry] as a single-line logfmt-style [key=value] string, e.g.
    ["method=GET path=/users/42 status=200 duration_us=184 request_id=req-1 bytes=128"].
    Values containing spaces, quotes, or escapes are quoted; control
    characters ([\\r], [\\n], [\\000], and other C0/DEL bytes) are escaped so
    untrusted paths or [X-Request-Id] headers cannot forge log lines.
    Absent [request_id] / [response_bytes] render as [-]. *)
val format_entry : entry -> string

(** Structured telemetry middleware: invokes [on_entry] once per completed
    request with monotonic elapsed microseconds ([duration_us >= 0]), the
    [X-Request-Id] header (response headers first, then request headers) when
    present, and the exact response body byte length — [None] for streaming
    bodies. [on_entry] must not raise; callback failures are ignored. *)
val structured : on_entry:(entry -> unit) -> Ax_core.Middleware.t
