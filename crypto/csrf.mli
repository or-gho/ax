(** [make ?cookie_name ?header_name ()] double-submit CSRF middleware.

    Safe methods ([Get], [Head], [Options]) pass through; if the request
    carries no [cookie_name] cookie, a fresh 24-byte token (hex-encoded) is
    generated via [Mirage_crypto_rng.generate] and set on the response via a
    [Set-Cookie] header.

    State-changing methods require the [cookie_name] cookie to equal the
    [header_name] header (non-empty, constant-time comparison); on mismatch a
    [403 Forbidden] response is returned without calling the inner handler. *)
val make : ?cookie_name:string -> ?header_name:string -> unit -> Ax.Middleware.t
