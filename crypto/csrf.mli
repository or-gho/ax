(** [make ?cookie_name ?header_name ()] double-submit CSRF middleware.

    Safe methods ([Get], [Head], [Options]) pass through; if the request
    carries no [cookie_name] cookie, a fresh 24-byte token (hex-encoded) is
    generated via [Mirage_crypto_rng.generate] and set on the response via a
    [Set-Cookie] header.

    State-changing methods require the [cookie_name] cookie to equal the
    [header_name] header (non-empty, constant-time comparison); on mismatch a
    [403 Forbidden] response is returned without calling the inner handler. *)
val make : ?cookie_name:string -> ?header_name:string -> unit -> Ax.Middleware.t

(** Generates a fresh hex-encoded CSPRNG token (24 random bytes).
    Initializes the [mirage-crypto-rng] default generator on first use,
    so callers never hit [Unseeded_generator]. *)
val token : unit -> string

(** Constant-time string equality (SHA-256 digest comparison). *)
val equal : string -> string -> bool

(** Returns the session-bound CSRF token for [session], generating and
    storing one under [session_key] (default ["csrf_token"]) when absent.
    Returns [(token, session')] where [session'] must be committed for the
    token to persist. *)
val session_token : ?session_key:string -> Session.t -> string * Session.t

(** Verifies a no-JS HTML form submission: extracts the urlencoded form
    field [field_name] (default ["_csrf"]) from the request body and
    constant-time compares it against the token stored under
    [session_key] in [session]. Returns [false] when either side is
    missing. *)
val verify_form
  :  ?field_name:string
  -> ?session_key:string
  -> Session.t
  -> Ax.Context.t
  -> bool

(** Form-friendly double-submit CSRF middleware bound to [Session].
    Safe methods ensure a token exists in the session (committing a
    [Set-Cookie] only when a new token was created); state-changing
    methods require the [field_name] form field to match the session
    token, else [403 Forbidden]. Intended to wrap handlers that render
    and process plain HTML forms; for header-based SPAs keep using
    {!make}. *)
val make_form
  :  ?field_name:string
  -> ?session_key:string
  -> secret:Signed_cookie.secret
  -> unit
  -> Ax.Middleware.t
