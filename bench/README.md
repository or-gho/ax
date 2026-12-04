# `bench/` Box

**Purpose:** Performance benchmarks for all framework components.

**Owns:**
- Microbenchmarks for individual operations
- Integration benchmarks for complete request/response cycles
- Performance regression detection
- Benchmark utilities and harness

**Does not do:**
- Shipping with the library (benchmark code is not part of the distribution)
- Production code execution

**Inputs:** Framework components and their specs

**Outputs:** Performance metrics and regression reports

**Depends on:**
- All framework boxes (`io/`, `http1/`, `core/`, `router/`, `middleware/`, `extract/`, `lib/`)
- Benchmarking framework (e.g., Benchmark, Core_bench, etc.)

**Depended on by:** CI/CD pipeline

**Invariants:**
- Benchmarks must be representative of real usage
- Performance regressions must be caught early
- Benchmarks must be stable and reproducible

**Children:**
- `micro/` - Microbenchmarks for individual operations
- `integration/` - Integration benchmarks for complete flows
- `harness/` - Benchmark harness and utilities
- `data/` - Benchmark data and scenarios

**Open questions:**
- What benchmarking framework to use?
- What's the baseline performance target?
- How to handle benchmark variability?

## Implementation

- `bench_harness.ml` — dependency-free harness (`Stdlib` + `Unix.gettimeofday`
  + `Gc.quick_stat`): 10k-iteration warmup, calibrated `N` iterations, reports
  ops/sec, ns/op, and heap words/op (empty-loop baseline subtracted). Prints a
  Markdown table.
- `bench_ax.ml` — scenarios: router lookup (Simple vs Radix, 51 routes,
  early/middle/late/param/404 probes plus canonical `router.radix_hit` /
  `router.radix_miss` rows), HTTP/1.1 request parsing (`http1.parse_get`,
  `http1.parse_post`), response serialization (`http1.serialize.alloc`,
  `http1.serialize_into`), in-memory `App.handle` pipeline
  (`pipeline.app_handle`), `io.connection_feed` (feed + drain on the worker
  write slab), `poller.wait` (socketpair readiness latency, epoll/poll via
  `AX_POLLER`), `ws.decoder_feed` (masked client frame decode),
  `rpc.decode_response` (typed RPC output decode), single-stream loopback
  TCP keep-alive (`tcp.loopback`), and `tcp.concurrent_4w` — 8 concurrent
  keep-alive client threads × 1,000 requests through
  `Ax_io.Server.serve ~workers:4` (SO_REUSEPORT + `poll(2)` worker pool),
  8,000 requests total.
- `compare/` — ephemeral cross-framework HTTP benchmark harness (Nix flake
  + `oha`); see [Cross-framework comparison](#cross-framework-comparison)
  below. Excluded from the dune build via `(data_only_dirs compare)`.

Run with `dune build @bench` (or `dune exec bench/bench_ax.exe`). Filter by
substring, e.g. `bench_ax.exe --micro` (skip TCP) or
`bench_ax.exe tcp.concurrent_4w`.

## Baseline Results (`main`, OCaml 5.5.0, this machine)

| Benchmark | Iterations | ops/sec (main) | ns/op (main) | words/op (main) | ops/sec (oxcaml 5.4.0-ox9) | words/op (oxcaml) |
|---|---:|---:|---:|---:|---:|---:|
| router.simple.early | 100000 | 297196 | 3364.8 | 741.86 | 421541 | 740.00 |
| router.radix.early | 100000 | 12569086 | 79.6 | 15.73 | 12279126 | 16.00 |
| router.simple.middle | 100000 | 149248 | 6700.2 | 1979.18 | 186144 | 1976.00 |
| router.radix.middle | 100000 | 3671324 | 272.4 | 41.94 | 4633720 | 42.00 |
| router.simple.late | 100000 | 152500 | 6557.4 | 1979.17 | 188366 | 1976.00 |
| router.radix.late | 100000 | 2567726 | 389.4 | 41.94 | 2856338 | 42.00 |
| router.simple.param | 100000 | 144159 | 6936.8 | 2047.34 | 175365 | 2040.00 |
| router.radix.param | 100000 | 5735643 | 174.3 | 52.43 | 6821227 | 54.00 |
| router.simple.404 | 100000 | 158637 | 6303.7 | 1945.10 | 206522 | 1947.00 |
| router.radix.404 | 100000 | 47100550 | 21.2 | 0.00 | 49240479 | 0.00 |
| router.radix_hit | 100000 | 5663463 | 176.6 | 52.43 | 6870502 | 54.00 |
| router.radix_miss | 100000 | 47505992 | 21.0 | 0.00 | 50914105 | 0.00 |
| http1.parse_get | 100000 | 1513113 | 660.9 | 191.36 | 2237392 | 106.00 |
| http1.parse_post | 100000 | 493510 | 2026.3 | 542.63 | 787116 | 257.00 |
| http1.serialize.alloc | 100000 | 3686620 | 271.3 | 62.91 | 3820575 | 50.00 |
| http1.serialize_into | 100000 | 3648553 | 274.1 | 44.56 | 3918336 | 29.00 |
| pipeline.app_handle | 100000 | 831664 | 1202.4 | 188.74 | 1085435 | 160.00 |
| io.connection_feed | 100000 | 625473 | 1598.8 | 225.44 | 753568 | 143.00 |
| poller.wait | 20000 | 281471 | 3552.8 | 0.00 | 238806 | 0.00 |
| ws.decoder_feed | 100000 | 1063297 | 940.5 | 57.67 | 2162904 | 50.00 |
| rpc.decode_response | 100000 | 65566734 | 15.3 | 5.24 | 66481281 | 2.00 |
| tcp.loopback | 5000 | 9260 | 107991.8 | 871.45 | 10363 | 774.00 |
| tcp.concurrent_4w | 8000 | 13355 | 74881.0 | 895.39 | 38759 | 795.85 |

Reproduce:

```sh
just bench-micro                                        # all non-TCP rows
dune build @bench && ./_build/default/bench/bench_ax.exe tcp.concurrent_4w
dune build @bench && ./_build/default/bench/bench_ax.exe tcp.loopback
```

Notes:

- `Ax_router.Radix` is 17–41× faster than `Ax_router.Simple` across all probe
  categories; `Simple` cost grows linearly with route count (early→late),
  `Radix` stays flat.
- `http1.parse_*` measures a fresh parser per request (alloc included);
  `serialize.alloc` rebuilds the `Response.t` per iteration because
  `Body.take` consumes bodies (single-use by contract).
- `io.connection_feed` mirrors the worker steady-state keep-alive loop:
  one reusable 32 KiB slab per "worker", `feed` + `read_out` drain per
  request.
- `poller.wait` is socketpair ping-pong readiness latency; run under
  `AX_POLLER=epoll` or `AX_POLLER=poll` to compare backends (selected
  backend is printed after the table).
- `ws.decoder_feed` decodes one masked 256-byte client text frame per
  iteration; `rpc.decode_response` decodes a typed `int` RPC output.
- `tcp.loopback` is a sequential ping-pong (one outstanding request), so
  ns/op reflects syscall + context-switch latency, not pipelined throughput.
- `tcp.concurrent_4w` measures aggregate throughput of the 4-domain worker
  pool (8 keep-alive clients × 1,000 requests). On OCaml 5.5 it now beats
  the single stream (~13.4K vs ~9.3K ops/sec) — the multicore overhead seen
  on OCaml 5.4 is gone; `words/op` remains the oxcaml comparison metric.
- `words/op` is the OxCaml comparison metric: the zero-allocation branch
  should drive parser/serializer/router numbers toward ~0.

## OxCaml branch results (`5.4.0-ox9`, this machine)

> Historical: measured on stock OCaml **5.4** vs an earlier oxcaml
> snapshot. Current numbers for both tracks live in the
> [Baseline Results](#baseline-results-main-ocaml-550-this-machine)
> table above (`main` = OCaml 5.5, `oxcaml` = 5.4.0-ox9).

Batch 9A landed the zero-allocation hot path: span-backed
`Request`/`Headers` fields (`int16#` offset+length into the caller's
buffer, >32 KiB falls back to heap strings), `while`-loop byte scanners
guarded by paired slice-bounds `assert`s, `[@zero_alloc]`-verified leaf
helpers under `-zero-alloc-check default`, and direct-to-buffer response
serialization. Batch 9D made `App.t` a fully immutable record whose route
table is a persistent `Ax_router.Radix.t` snapshot (path-copying `add`,
list-based duplicate set — no `Hashtbl`, no mutable nodes), so worker
domains share it without locks; `pipeline.app_handle` now dispatches
through the radix trie. Public `Ax` API and `.mli` contracts are unchanged.

| Benchmark | ops/sec (main) | ops/sec (oxcaml) | ns/op (main) | ns/op (oxcaml) | words/op (main) | words/op (oxcaml) | Δ words |
|---|---:|---:|---:|---:|---:|---:|---:|
| http1.parse.get | 941,592 | 1,890,391 | 1062.0 | 529.0 | 319.81 | 131.00 | −59% |
| http1.parse.post | 313,586 | 673,506 | 3188.9 | 1484.8 | 884.72 | 279.00 | −69% |
| http1.serialize.alloc | 1,436,573 | 3,417,060 | 696.1 | 292.6 | 157.27 | 72.00 | −54% |
| http1.serialize_into | 1,379,805 | 4,241,426 | 724.7 | 235.8 | 159.90 | 42.00 | −74% |
| pipeline.app_handle | 473,750 | 610,624 | 2110.8 | 1637.7 | 508.56 | 428.00 | −16% |

Residual `words/op` is dominated by the `Request.t`/`Response.t` values
themselves (method, target spans, header pairs) — parsing can no longer
avoid materializing the result record, only the intermediate substrings
and header-block cons cells are gone.

Zero-allocation is enforced, not just measured: `types/dune` and
`http1/dune` compile with `-zero-alloc-check default`, and
`test/test_http1.ml` / `test/test_io.ml` carry a `zero-alloc hot path`
`ppx_expect` block asserting `minor_words` deltas — `Headers.mem`,
`Ax_io.Buffers.{write,read,consume}` measure exactly `0`; `feed`,
`serialize_into`, `Target.path`, and `Connection.{feed,read_out}`
snapshot their exact residual allocations so any regression fails the
suite.

## Cross-framework comparison (`bench/compare/`)

`bench/compare/` contains a self-contained, Nix-flake benchmark harness
comparing ax against Axum (Rust), Gin (Go), and Hono (Bun) on three
TechEmpower-style endpoints (`GET /plaintext`, `GET /json`,
`GET /users/:id`). It is excluded from the dune build
(`(data_only_dirs compare)` in `bench/dune`), so `dune build`/`@runtest`
never see it.

Targets (all minimal, identical responses, 4 workers each):

- `ax_server.ml` — ax + ax-yojson, `workers = 4`, SO_REUSEPORT; built with
  the opam-installed `ax`/`ax-yojson` via `ocamlfind` (the nix shell only
  provides the *other* toolchains).
- `rust_axum/` — axum 0.8 + tokio multi-thread (4 worker threads).
- `go_gin/` — gin ReleaseMode, `GOMAXPROCS=4`.
- `ts_hono/` — hono on Bun.

Reproduce (requires Nix with flakes enabled):

```sh
nix develop ./bench/compare -c ./bench/compare/run_compare.sh --duration 10s --connections 64 --threads 4
# subset: --targets ax,rust,go,ts   faster smoke: --duration 2s --connections 8
```

The script builds each server once (cargo/go/bun install are cached by the
toolchains), then for every target: picks an ephemeral port, waits for a
`/plaintext` healthcheck, runs a 2s `oha` warmup, and measures 10s `oha`
runs per endpoint. Output is a Markdown table with req/sec, p50, p99, and
main-process RSS (MB). `--skip-build` reuses previous binaries.

### OxCaml (`5.4.0-ox9`) ax numbers

With the OxCaml opam switch (`~/.opam/5.4.0-ox9`) prepended to `PATH`
inside `nix develop`, the same harness measures ax on OxCaml
(`ocamlfind ocamlopt -version` = `5.4.0+ox`; the target label is detected
dynamically, so the row prints `ax (OCaml 5.4.0+ox, 4 workers)`):

| Endpoint | req/sec (oxcaml) | p50 (ms) | p99 (ms) | RSS (MB) |
|---|---:|---:|---:|---:|
| `/plaintext` | 140757.7 | 0.210 | 3.157 | 44.9 |
| `/json` | 141441.5 | 0.211 | 2.944 | 44.9 |
| `/users/42` | 140537.2 | 0.238 | 2.798 | 44.9 |

The same harness on stock OCaml 5.5 measured ~122–144K req/sec across
the three endpoints (run-to-run variance ~±8%); OxCaml is in the same
throughput band with higher RSS.

### Full Cross-Framework Comparison (64 connections, 10s, 4 workers)

Recorded on `main` (`aee9eb39`+), OCaml 5.5.0 vs OxCaml 5.4.0+ox, with
`nix develop ./bench/compare -c ./bench/compare/run_compare.sh --duration 10s --connections 64 --threads 4` (oha 1.17, warmup 2s per target).
Hardware: `Linux 6.18.58.1-microsoft-standard-WSL2 x86_64`, AMD Ryzen 5
PRO 4650G (4 cores/threads visible to the guest).

| Target | Endpoint | req/sec | p50 (ms) | p99 (ms) | RSS (MB) |
|---|---|---:|---:|---:|---:|
| ax (OCaml 5.5.0, 4 workers) | `/plaintext` | 135641.3 | 0.239 | 2.944 | 21.4 |
| ax (OCaml 5.5.0, 4 workers) | `/json` | 130735.7 | 0.244 | 3.077 | 21.4 |
| ax (OCaml 5.5.0, 4 workers) | `/users/42` | 126376.3 | 0.252 | 3.255 | 21.4 |
| rust (axum + tokio, 4 workers) | `/plaintext` | 109384.6 | 0.430 | 2.385 | 5.5 |
| rust (axum + tokio, 4 workers) | `/json` | 102900.2 | 0.469 | 2.486 | 5.5 |
| rust (axum + tokio, 4 workers) | `/users/42` | 101062.0 | 0.475 | 2.556 | 5.5 |
| go (gin, GOMAXPROCS=4) | `/plaintext` | 80668.1 | 0.394 | 5.382 | 18.4 |
| go (gin, GOMAXPROCS=4) | `/json` | 64683.6 | 0.429 | 6.675 | 18.4 |
| go (gin, GOMAXPROCS=4) | `/users/42` | 71059.6 | 0.392 | 6.293 | 18.4 |
| ts (hono on bun) | `/plaintext` | 47760.1 | 1.280 | 2.770 | 43.4 |
| ts (hono on bun) | `/json` | 41672.2 | 1.453 | 3.022 | 43.4 |
| ts (hono on bun) | `/users/42` | 38052.9 | 1.604 | 3.321 | 43.4 |

ax on OxCaml (`./bench/compare/run_oxcaml.sh`, same harness, switch
`5.4.0-ox9` — the target label auto-detects `5.4.0+ox`):

| Target | Endpoint | req/sec | p50 (ms) | p99 (ms) | RSS (MB) |
|---|---|---:|---:|---:|---:|
| ax (OCaml 5.4.0+ox, 4 workers) | `/plaintext` | 114812.0 | 0.441 | 2.569 | 45.0 |
| ax (OCaml 5.4.0+ox, 4 workers) | `/json` | 111358.9 | 0.399 | 2.978 | 45.0 |
| ax (OCaml 5.4.0+ox, 4 workers) | `/users/42` | 105109.9 | 0.420 | 3.246 | 45.0 |

Notes: run-to-run variance on this WSL2 guest is ~±8%; ax on OCaml 5.5 led
all four frameworks on req/sec and p50 across all three endpoints, while
OxCaml ax traded ~10–20% throughput for ~2× RSS. `run_oxcaml.sh` is a thin
wrapper that `eval`s `opam env --switch=5.4.0-ox9` before delegating to
`run_compare.sh --targets ax`.
