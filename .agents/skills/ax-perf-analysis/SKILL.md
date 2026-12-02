
---
name: ax-perf-analysis
description: Reproducible allocation attribution, hot-path inspection, and benchmarking workflow for ax (upstream OCaml 5.5 on main and OxCaml 5.4.0+ox on oxcaml). Load before any performance, allocation-reduction, or benchmark task.
---

# `ax` Performance Analysis & Allocation Optimization Playbook

## 1. Workflow & Cross-Branch Rules
1. **Optimize on `main` (`~/ax`) first:** Author and validate all changes on `main` using upstream OCaml 5.5 before forward-merging onto `oxcaml` (`~/ax-oxcaml`, OxCaml `5.4.0+ox`).
2. **Keep `main` standard OCaml 5.5:** Do not introduce OxCaml-only syntax (`local_`, `exclave_`, unboxed layouts) on `main`.
3. **Correctness before optimization:** Every optimization batch must pass existing functional, property (QCheck), and semantic regression tests before any allocation number is accepted.
4. **Compiler-specific validation gates:**
   - **On `main` (OCaml 5.5):** Zero compiler warnings under the project's warning flags (including Warning 50 for un-attached documentation comments).
   - **On `oxcaml` (OxCaml `5.4.0+ox`):** Verify public API compatibility, generated build artifacts, zero standard OCaml warnings, and zero OxCaml-specific alerts (`-zero-alloc-check` on `types/dune`, `http1/dune`, etc.).

---

## 2. Reproducible Allocation Attribution Methodology

Allocation attribution is **mandatory before editing code**. Never assume where words are allocated or treat unverified numbers as acceptance criteria.

### 2.1 Measurement Protocol
- **Inspect existing harnesses first:** Read the existing `alloc_delta` helpers in `test/test_router.ml` and `test/test_io.ml` before writing new measurements and preserve their established boundaries.
- **Avoid intrusive GC triggers in hot loops:** Do **not** call `Gc.compact ()` or `Gc.full_major ()` immediately before and after every measured loop—both alter heap state and introduce extraneous GC work.
- **Warmup until steady state:** Do not rely on a fixed warmup count alone. Run repeated warmup passes until consecutive samples stabilize—especially for stateful paths such as `Date_cache`, lazy tables, and ring buffers.
- **Raw vs. control-adjusted reporting:**
  1. Sample `Gc.minor_words ()` around a tight loop—typically `K = 1_000` or `10_000` iterations as a starting point, not a mandatory count—alongside an empty-loop diagnostic control (`ctrl`). Choose a different count when needed to produce a reliable measurement for the target function.
  2. Report the **raw measured allocation per op** and, only when the control is demonstrably comparable to the measured call pattern, the `ctrl`-adjusted value separately. Never silently subtract `ctrl` or present adjusted results as more authoritative than raw measurements.
  3. Run multiple repeated samples (at least 3 runs) under identical compiler version, build profile, inputs, and single-domain conditions (no concurrent background domains allocating during measurement). Report the individual samples and their spread, using a median or other clearly stated summary. If measurements remain unstable, report that uncertainty rather than spending excessive time chasing stability or presenting a misleading single number.
  4. If `ctrl` spikes (e.g., `ctrl = 101` vs typical `ctrl = 14`), investigate why process-wide `Gc.stat` shifted rather than blindly adjusting expect snapshots.
- **Measure both micro and macro boundaries:** Capture before/after allocations for the **specific function** being changed (`Radix.lookup`, `Http1.parse`, `App.handle`, etc.) *in addition* to end-to-end `connection.feed`. Do not assume isolated sub-stage counts sum linearly to `connection.feed`, as stages may share state or have distinct measurement boundaries.

### 2.2 State-Dependent Zero-Allocation Invariants vs. Aspirational Targets
- **Hard zero-allocation invariants (must remain `0` words under these exact preconditions):**
  - `Connection.read_out`: Steady-state slice dequeue when output data is queued and no ring compaction/reallocation is triggered (`= 0` words).
  - `Writev.writev_arrays`: Direct C FFI `writev` call over pre-populated `(d, o, l)` parallel arrays with pre-allocated `iovec` scratch state (`= 0` words).
  - `Date_cache.now_string`: Warm cache hit within the same integer epoch second, including the atomic cache lookup and string return (`= 0` words).
  - `Radix.lookup` (404 / failed match): Lookup of an unregistered path on a pre-built `Radix.t` returning `None` / miss through the measured lookup entry point without allocating capture lists or error records (`= 0` words).
- **Aspirational reduction targets (hypotheses to guide profiling, NOT pass/fail gates):**
  - `Radix.lookup` static match (currently ~40 words on both branches)
  - `core handle` / `App.handle` (currently ~36 words on `main`, ~38 on `oxcaml`)
  - `http1` parse & serialize (currently ~219 / ~119 words on `main`; ~78 / ~20 words on `oxcaml`)
- **Invariant revalidation scope:** Revalidate every hard invariant affected by the change, including invariants that share modified code or relevant compiler-sensitive paths. A full invariant sweep is required for broad changes, shared low-level changes, compiler/toolchain changes, or an explicit batch-level verification. Do not remeasure every unrelated invariant for every narrow optimization, and never weaken an affected hard invariant simply because it is inconvenient to preserve.

---

## 3. Prioritized Hot-Path Inspection Guide

Use this order as a prioritization guide after profiling, not a rigid checklist. The tactics suggested below—avoiding a particular Stdlib function, deferring construction, reusing constants, or changing a data structure—are profiling hypotheses, not mandatory transformations; none is automatically faster or lower-allocation. Inspect generated representations and measure the actual allocation site before implementing such changes:

### Priority 1: `router/` (`radix.ml`, `params.ml`)
- Inspect what allocates during a static route match (~40 words): check whether zero-parameter matches construct fresh parameter maps/lists, result wrappers, or intermediate closures.
- Only return a shared empty `Params` value if `Params.t` is strictly immutable and the public API cannot mutate or expose shared state.
- Do not assume `option` or wrapper records allocate without checking the representation and compiler output.
- Any `String.unsafe_get` must establish `pos >= 0 && len >= 0 && pos + len <= String.length s` beforehand.

### Priority 2: `core/` (`context.ml`, `request.ml`, `response.ml`, `app.ml`)
- Check whether `App.handle` or `Context` construction allocates per-request maps, tables, or closures that could be deferred until accessed or composed once at `App` build time.

### Priority 3: `http1/` (`parser.ml`, `serializer.ml`)
- **URI / Query splitting:** Check if paths without `'?'` avoid `String.split_on_char '?'` (e.g., `String.index_opt` fast-path reusing the original string with an empty query).
- **Header handling:** Only reuse canonical header constants when exact case-insensitive HTTP matching semantics are preserved, unknown header names retain their original casing/representation where required, and profiling confirms an actual net allocation win.
- **Serialization:** Check for `Printf.sprintf`, `^` string concatenation, or temporary `Buffer.t` / `Bytes.create` allocations on common status/header paths.

### Priority 4: `io/` (`connection.ml`, `writev.ml`, `date_cache.ml`)
- Preserve the parallel `(d, o, l)` slice ring and verify any change keeps `Connection.read_out` and `Writev.writev_arrays` locked at `0` words under their defined preconditions.

---

## 4. Verification & Benchmark Commands

Inspect `test/dune` and `bench/dune` first to confirm exact target names in the active checkout:

1. **Typecheck & warnings check:**
   ```sh
   dune build @check
   ```
2. **Full test suite (unit, expect, QCheck property, E2E, examples, `mdx`):**
   ```sh
   dune build @all @runtest
   ```
   *(To run a single test executable directly during iteration, check its stanza in `test/dune`, e.g., `dune exec test/test_router.exe`.)*
3. **Benchmarks (build vs. execution):**
   - Build benchmark targets:
     ```sh
     dune build @bench -p ax
     ```
   - Execute the benchmark runner defined in `bench/dune` (e.g., `dune exec bench/bench_main.exe`—verify the exact executable name in `bench/dune` before running) to collect `words/op` and `ops/sec`. Compare before/after numbers using identical compiler, build profile, inputs, warmup, and iteration counts.

---

## 5. Required Audit Receipt Format

Every optimization batch must end with an Audit Receipt containing the evidence applicable to that batch. Report what exists; never fabricate numbers or require measurements that are unavailable or irrelevant—state explicitly when evidence is missing and why.

1. **Allocation measurements:** Always report before/after `Gc.stat` numbers for the target function when claiming an allocation improvement (raw and `ctrl`-adjusted values reported separately per §2.1, plus sample spread/summary). Include the relevant end-to-end path (`connection.feed`) when the change can affect it; mark it not applicable when it cannot.
2. **Benchmark results:** Include a before/after benchmark table (`words/op` and `ops/sec` under identical conditions) when the change is expected to affect throughput or latency and a suitable benchmark exists; otherwise state that no applicable benchmark is available.
3. **Zero-allocation invariants:** Confirm every invariant affected by the change under its exact preconditions, including shared-code and compiler-sensitive paths per §2.2. Mark unrelated invariants as not applicable rather than inventing measurements.
4. **Correctness & regression verification:** Strict—run the relevant test gates (`dune build @check`, `dune build @all @runtest`, plus `example09 --test` and `mdx` where applicable) without weakening tests or accepting performance gains that break existing behavior. The full test suite remains the standard verification target for a completed optimization batch.
5. **Cross-branch & static audit:** `jj diff --stat`, `jj status`, `jj log -n 5`, bounds checks on any `unsafe_*` calls, zero compiler warnings/alerts, and readiness for `oxcaml` forward-merge where applicable to the batch.
