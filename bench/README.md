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
- `bench_ax.ml` — six scenarios: router lookup (Simple vs Radix, 51 routes,
  early/middle/late/param/404 probes), HTTP/1.1 request parsing (small GET,
  ~420 B POST), response serialization (`serialize` vs `serialize_into`),
  in-memory `App.handle` pipeline (Radix + Logger + Cors + Extract),
  single-stream loopback TCP keep-alive (`Ax_io.Listener` port 0 +
  `Ax_io.Connection`), and `tcp.concurrent_4w` — 8 concurrent keep-alive client
  domains × 1,000 requests through `Ax_io.Server.serve ~workers:4`
  (SO_REUSEPORT + `poll(2)` worker pool), 8,000 requests total.

Run with `dune build @bench` (or `dune exec bench/bench_ax.exe`).

## Baseline Results (stock OCaml 5.4, this machine)

| Benchmark | Iterations | ops/sec | ns/op | words/op |
|---|---:|---:|---:|---:|
| router.simple.early | 100000 | 399453 | 2503.4 | 537.39 |
| router.radix.early | 100000 | 10004064 | 100.0 | 57.67 |
| router.simple.middle | 100000 | 204339 | 4893.8 | 1315.96 |
| router.radix.middle | 100000 | 3997735 | 250.1 | 125.83 |
| router.simple.late | 100000 | 195253 | 5121.6 | 1315.96 |
| router.radix.late | 100000 | 3062229 | 326.6 | 125.83 |
| router.simple.param | 100000 | 192769 | 5187.6 | 1384.11 |
| router.radix.param | 100000 | 3647221 | 274.2 | 138.94 |
| router.simple.404 | 100000 | 227894 | 4388.0 | 1281.88 |
| router.radix.404 | 100000 | 8200809 | 121.9 | 41.94 |
| http1.parse.get | 100000 | 941592 | 1062.0 | 319.81 |
| http1.parse.post | 100000 | 313586 | 3188.9 | 884.72 |
| http1.serialize.alloc | 100000 | 1436573 | 696.1 | 157.27 |
| http1.serialize_into | 100000 | 1379805 | 724.7 | 159.90 |
| pipeline.app_handle | 100000 | 473750 | 2110.8 | 508.56 |
| tcp.loopback | 5000 | 8005 | 124927.0 | 1098.47 |
| tcp.concurrent_4w | 8000 | 869 | 1150933.6 | 800.99 |

Notes:

- `Ax_router.Radix` is 17–41× faster than `Ax_router.Simple` across all probe
  categories; `Simple` cost grows linearly with route count (early→late),
  `Radix` stays flat.
- `http1.parse.*` measures a fresh parser per request (alloc included);
  `serialize.alloc` rebuilds the `Response.t` per iteration because
  `Body.take` consumes bodies (single-use by contract).
- `tcp.loopback` is a sequential ping-pong (one outstanding request), so
  ns/op reflects syscall + context-switch latency, not pipelined throughput.
- `tcp.concurrent_4w` measures aggregate throughput of the N-domain worker
  pool. On stock OCaml 5.4 it is *slower* per-request than the single stream
  (more domains → more GC safepoint/scheduling overhead on 4 cores); a
  `workers=1` control run measured ~4.4K ops/sec vs ~0.9K at `workers=4`.
  This is precisely the multicore overhead the OxCaml branch should attack —
  the numbers are the baseline to beat, not a target.
- `words/op` is the OxCaml comparison metric: the zero-allocation branch
  should drive parser/serializer/router numbers toward ~0.

## OxCaml branch results (`5.4.0-ox9`, this machine)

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
