# Audit — `main` branch (normal OCaml)

Scope: `core/`, `router/`, `extract/`, `test/`, `bench/`, box READMEs.
Note: this audit was originally run against the `oxcaml` workspace; findings were
re-verified against the `main` tree, which differs (mutable routers, `?router`
packing in `App.create`, no OxCaml syntax). Several oxcaml-side findings were
already fixed on `main` or do not apply.

## Fixed

- **`core/context.ml` — data race on `create_key`.** `next_stamp` was a plain
  `ref` bumped with `incr`; `io/server.ml` runs handlers on `Domain.spawn`
  workers, so concurrent `create_key` calls could hand out duplicate stamps and
  break the type-safe key invariant. Now uses `Atomic.fetch_and_add`.
- **`core/middleware.ml{,i}` — dead API.** `Ax_middleware.identity` was unused
  anywhere in the repo; removed (`chain []` already is the identity).
- **`extract/` — duplicated percent-decoding scaffolding.** `query.ml` and
  `cookies.ml` shared ~70 lines of `hex_val`/`decode`/`split_pair`/`find`/
  `pairs` that differed only in `+`-as-space, trimming, and separators. Moved
  to a private `extract/internal.ml` (`parse_pairs`, `parse_int`, `decode`,
  `trim`, `find`, `split_pair`); it is not re-exported by `Extract`.
- **`extract/cookies.ml` — inconsistent whitespace.** Pair splitting trimmed
  SP/HTAB but the empty-part check used `String.trim` (all whitespace). Both
  now use the same OWS trim, matching cookie syntax.
- **Extractor naming drift.** `Headers`/`Cookies` exposed `get`/`get_opt`
  while `Params`/`Query` exposed `string`/`string_opt` for the same concept.
  Unified on `string`/`string_opt`; callers updated (`crypto/csrf.ml`,
  `crypto/signed_cookie.ml{,i}`, `test/test_extract.ml`, `extract/README.md`).
- **Missing optional variants.** Added `Query.int_opt`, `Params.int_opt`,
  `Params.uuid_opt` (absent-field → `Ok None`; malformed → `Invalid_format`).
  Covered by a new `ppx_expect` test in `test/test_extract.ml`.
- **`router/radix.ml`, `router/path_pattern.ml` — bare `assert false`.**
  Documented as unreachable: `Path_pattern.compile` rejects duplicate
  parameter names, so `Params.of_list` cannot fail on router-produced captures.
- **`router/interface.mli` / `router/router.mli` — undocumented dual
  implementations.** Documented that `Simple` (linear scan, the
  `App.create` default/reference) and `Radix` (segment trie, opt-in via
  `~router`) are kept outcome-identical, enforced by the `QCheck` oracle in
  `test/test_router.ml`, and that `add` mutates in place while still
  requiring callers to use the returned `t`.

## Verified — no change needed

- **Double status-code assert** (`core/handler.ml`, `core/app.ml`). Kept
  deliberately: `Handler.apply` is the callee-side airlock for the raw
  `Handler.t` contract; `App.handle` is the caller-side airlock for the
  middleware-composed result, which middleware may replace. Different seams,
  both required by the paired-contracts discipline.
- **`Context.assert_valid` in dispatch.** Already present in `App.handle`
  before `Ax_middleware.chain` (plus the callee-side assert in `Handler.apply`).
- **`Ax_router.Radix.registered` duplicate check.** Already a `Hashtbl` on `main`
  (the O(N) assoc list was oxcaml-side only). `Simple`'s linear scan is
  setup-time only.
- **`Path_pattern.split_path` visibility.** Kept public: third-party
  `Ax_router.S` implementations (selectable via `App.create ~router`) need it to
  implement `lookup`.
- **`Error_handling.of_exception` discards the exn.** Intentional — handler
  exceptions must not leak internals into responses; `_exn` documents it.

## Audit receipts

- `core/`: deleted `Ax_middleware.identity`; fixed `create_key` race.
- `router/`: docs + unreachability comments only; no dead code found.
- `extract/`: deleted ~70 duplicated lines into `extract/internal.ml`;
  unified naming; added `int_opt`/`uuid_opt`.
- `test/`: one new expect test; all existing snapshots unchanged.
- Remaining blockers: none.
