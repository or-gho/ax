# `ax-crypto` (Optional Crypto Helpers)

**Purpose:** Optional security conveniences for `ax`, isolated so core `ax`
stays free of third-party runtime dependencies.

**Owns:**
- `Ax_crypto.Signed_cookie` — HMAC-SHA256 signed cookies
  (`secret_of_string` requires >= 32 bytes, `sign`/`verify` use constant-time
  `Digestif.SHA256.equal`, `extract` reads + verifies a cookie).
- `Ax_crypto.Csrf` — double-submit CSRF: `make` middleware (safe methods pass
  through, issuing a fresh 24-byte token cookie when absent; state-changing
  methods require cookie == `X-CSRF-Token` header or get `403`), plus
  form-friendly helpers — `token`/`equal` (RNG-safe CSPRNG token +
  constant-time compare), `session_token`/`verify_form` (session-bound
  token for no-JS `<form>` posts), and `make_form` middleware.
- `Ax_crypto.Session` — stateless HMAC-signed key-value session cookies:
  hex-framed payload (RFC 6265-safe for arbitrary bytes), `load`/`commit`/
  `clear` pure-response pipes, and an `Atomic.t`-backed dirty-checked
  middleware that only emits `Set-Cookie` when the session changed.

**Depends on:** `ax`, `digestif`, `mirage-crypto-rng` (+ its `unix`
sub-library for RNG auto-initialization).

**Usage:**

```ocaml
open Ax_crypto

let secret = Signed_cookie.secret_of_string "0123456789abcdef0123456789abcdef"

(* Pure pipe: load the session from the request context, mutate it, and
   attach a fresh signed Set-Cookie header to the response. *)
let save_user ctx resp =
  let sess = Session.load ~secret ctx in
  Session.commit ~secret (Session.set "user" "ada" sess) resp

(* Middleware flow: [Session.middleware] loads the session into a per-request
   slot; handlers read it with [Session.from_context] and mutate it with
   [Session.update_context]. The response only gets a Set-Cookie header when
   the session was actually modified (dirty check). *)
let session_mw () = Session.middleware ~secret ()

let touch_session ctx =
  let sess = Session.from_context ctx in
  if Session.get "visited" sess = None then
    Session.update_context (fun s -> Session.set "visited" "1" s) ctx
```
