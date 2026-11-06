# `ax-compress` (Optional Compression Middleware)

**Purpose:** Optional response-compression middleware shipped as a separate
package so the core `ax` library stays free of third-party runtime
dependencies (OxCaml-ready).

**Owns:** `Compress.make` — a `handler -> handler` middleware that deflates
response bodies at or above `min_bytes` (default 1024) when the client sends
`Accept-Encoding: deflate`. Stale `Content-Length`/`Content-Encoding` headers
are stripped and the status code is preserved.

**Depends on:** `ax_types`, `core`, and `zip` (camlzip). Not depended on by
`ax`, `middleware`, `myframework`, or any other core box.

**Usage:**

```ocaml
(* Requires the optional [ax-compress] opam package. *)
open Ax

let app =
  App.create ()
  |> fun a -> App.use a (Compress.make ~min_bytes:1024 ())
```
