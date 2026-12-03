(lang dune 3.25)
(using mdx 0.4)

(name ax)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name ax)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends ocaml (mdx :with-test) (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("add topics" "to describe" your project)))

(package
 (name ax-compress)
 (synopsis "Optional compression middleware for ax (camlzip)")
 (description "Deflate response-compression middleware for ax, isolated so the core ax package has zero third-party runtime dependencies.")
 (depends ocaml zip (ppx_expect :with-test))
 (tags
  ("web" "framework" "middleware")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html

(package
 (name ax-yojson)
 (depends ocaml yojson (ppx_expect :with-test) (qcheck-core :with-test)))

(package
 (name ax-crypto)
 (depends ocaml digestif mirage-crypto-rng (ppx_expect :with-test) (qcheck-core :with-test)))

(package
 (name ax-tls)
 (depends ocaml tls x509 mirage-crypto-rng unix (ppx_expect :with-test)))

(package
 (name ax-rpc)
 (synopsis "Typed codec-agnostic RPC procedures for ax")
 (description "tRPC-style typed query/mutation procedures with pluggable codecs, mountable onto any Ax.App.t. Zero dependencies beyond ax.")
 (depends ocaml ax (ppx_expect :with-test) (qcheck-core :with-test))
 (tags
  ("web" "framework" "rpc")))
