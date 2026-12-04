(lang dune 3.25)
(using mdx 0.4)

(name ax)

(generate_opam_files true)

(source
 (github or-gho/ax))

(authors "or-gho <135854002+or-gho@users.noreply.github.com>")

(maintainers "or-gho <135854002+or-gho@users.noreply.github.com>")

(license Apache-2.0)

(documentation https://github.com/or-gho/ax#readme)

(package
 (name ax)
 (version "0.1.0~alpha")
 (synopsis "OCaml 5 web framework: typed routing, HTTP/1.1, WebSockets, and middleware")
 (description "ax is an OCaml 5.5 web framework providing a typed router, an HTTP/1.1 engine with streaming bodies, a Poller-based socket reactor with graceful shutdown, WebSocket support, and composable middleware (CORS, sessions, compression, static files).")
 (depends ocaml (mdx :with-test) (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("web" "framework")))

(package
 (name ax-compress)
 (version "0.1.0~alpha")
 (synopsis "Optional compression middleware for ax (camlzip)")
 (description "Deflate response-compression middleware for ax, isolated so the core ax package has zero third-party runtime dependencies.")
 (depends ocaml ax zip (ppx_expect :with-test))
 (tags
  ("web" "framework" "middleware")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html

(package
 (name ax-yojson)
 (version "0.1.0~alpha")
 (synopsis "Yojson body codec for ax")
 (description "JSON request/response body codec for ax backed by yojson.")
 (depends ocaml ax yojson (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("web" "framework")))

(package
 (name ax-crypto)
 (version "0.1.0~alpha")
 (synopsis "Session signing and crypto primitives for ax")
 (description "HMAC-SHA256 session cookies and constant-time crypto helpers for ax, built on digestif and mirage-crypto-rng.")
 (depends ocaml ax digestif mirage-crypto-rng (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("web" "framework" "crypto")))

(package
 (name ax-tls)
 (version "0.1.0~alpha")
 (synopsis "TLS termination helpers for ax")
 (description "TLS listener and certificate helpers for ax backed by the tls and x509 libraries.")
 (depends ocaml ax tls x509 mirage-crypto-rng unix (ppx_expect :with-test)))

(package
 (name ax-rpc)
 (version "0.1.0~alpha")
 (synopsis "Typed codec-agnostic RPC procedures for ax")
 (description "tRPC-style typed query/mutation procedures with pluggable codecs, mountable onto any Ax.App.t. Zero dependencies beyond ax.")
 (depends ocaml ax (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("web" "framework" "rpc")))
