(** Early request-body size guard middleware.

    Rejects requests whose declared [Content-Length] or materialized body size
    exceeds [max_bytes] with [413 Payload Too Large] before calling the
    downstream handler. *)

(** Construct a body-size limit middleware.
    @param max_bytes Maximum allowed request body size in bytes (must be [>= 0]).
    @param on_reject Custom rejection handler (default returns
      [413 Payload Too Large] with [Content-Type: text/plain; charset=utf-8]
      and body ["Payload Too Large"]).
    @raise Invalid_argument if [max_bytes < 0]. *)
val make
  :  ?on_reject:(Ax_core.Context.t -> Ax_types.Response.t)
  -> int
  -> Ax_core.Middleware.t
