# `ax-crypto` (Optional Crypto Helpers)

**Purpose:** Optional security conveniences for `ax`, isolated so core `ax`
stays free of third-party runtime dependencies.

**Owns:**
- `Ax_crypto.Signed_cookie` — HMAC-SHA256 signed cookies
  (`secret_of_string` requires >= 32 bytes, `sign`/`verify` use constant-time
  `Digestif.SHA256.equal`, `extract` reads + verifies a cookie).
- `Ax_crypto.Csrf` — double-submit CSRF middleware: safe methods pass through
  (issuing a fresh 24-byte token cookie when absent); state-changing methods
  require cookie == `X-CSRF-Token` header or get `403` without calling inner.

**Depends on:** `ax`, `digestif`, `mirage-crypto-rng`.

**Usage:**

```ocaml
open Ax

let secret = Ax_crypto.Signed_cookie.secret_of_string "0123456789abcdef0123456789abcdef"

let app =
  App.create ()
  |> fun a -> App.use a (Ax_crypto.Csrf.make ())
  |> fun a ->
  App.get a "/me" (fun ctx ->
      match Extract.run (Ax_crypto.Signed_cookie.extract ~secret "session") ctx with
      | Ok user_id -> Response.text ("user " ^ user_id)
      | Error _ -> Response.text ~status:Status.unauthorized "login required")
```
