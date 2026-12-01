---
name: ocaml-testing
description: Write self-updating ppx_expect snapshot tests, QCheck property tests, and mdx-verified README examples for each box.
---

# Testing Workflow (`mdx` + `ppx_expect` + `QCheck`)

## 1. Snapshot Testing with `ppx_expect`
Use Jane Street's `ppx_expect` (`(inline_tests)` + `(preprocess (pps ppx_expect))`) for parser outputs, error formatting, routing tables, and HTTP wire serialization.
- **Deterministic Text Dumpers:** Every core domain type (`Request.t`, `Response.t`, `Error.t`, `Params.t`) must expose a `pp : Format.formatter -> t -> unit` or `to_debug_string : t -> string` function so `ppx_expect` snapshots are clean, readable diffs.
- **Volatile Fields:** Mask non-deterministic values (timestamps, request IDs, random boundary tokens) with `<snap:ignore>` in helper printers before `print_endline`.
- **Update Loop:** Run `dune runtest` to view diffs and `dune promote` to accept updated snapshots—never hand-edit `[%expect {| ... |}]` blocks unless writing an initial spec.

## 2. Executable README Examples with `mdx`
Every box's `README.md` must include executable ```` ```ocaml ```` blocks that are verified by `dune runtest` and updated via `dune promote`.
- Configure `(using mdx 0.4)` in `dune-project`.
- Keep examples minimal, deterministic, and scoped to the box's public `.mli` contract.
- If an example needs a dependency, declare it in the owning library's `dune` file rather than relying on toplevel state.

## 3. Property-Based Testing with `QCheck`
Use `QCheck` via `qcheck-core` only. **`alcotest` is NOT used** in this project.
- Standardize property tests as `QCheck.Test.check_exn` calls inside `let%expect_test` blocks so failures print as expect-test diffs and pass/fail counts are promoted with `dune promote`.
- **Round-Trip Properties:** `Ax_http1.Response_serializer.serialize` followed by `Ax_http1.Request_parser` (for symmetric structures), `Path_pattern` formatting/matching, and `Extract` codec round-trips.
- **Chunking Invariance (`http1`):** Splitting any valid raw HTTP/1.1 byte stream at arbitrary chunk boundaries (`1..N` bytes) must yield the exact same `Request.t` and body as feeding the full buffer at once.
- **Router Equivalence:** Every `router` implementation (`simple`, etc.) must produce identical `(handler, params)` results for generated paths against a reference spec.

## 4. Zero-Allocation `minor_words` Assertions (OxCaml)
Every hot path covered by `.agents/skills/oxcaml-idioms/SKILL.md` must carry a dedicated `let%expect_test "zero-alloc hot path"` block that measures heap allocation with `Gc.quick_stat`:

```ocaml
let%expect_test "zero-alloc hot path" =
  let w0 = (Gc.quick_stat ()).Gc.minor_words in
  <exercise the hot path>
  let w1 = (Gc.quick_stat ()).Gc.minor_words in
  Printf.printf "minor_words_delta=%d\n" (int_of_float (w1 -. w0));
  [%expect {||}]
```

- **Snapshot, don't guess:** public entry points that must return heap values (`Ax_http1.Request_parser.feed`, `Ax_http1.Response_serializer.serialize_into`, `Ax_http1.Header_parser.feed`) record their *exact* measured `minor_words` delta in the `[%expect]` snapshot so any allocation regression fails the test immediately.
- **Hard `= 0` for helpers:** allocation-free helpers reachable from tests (`Ax_types.Headers.mem` on span-backed fields, `Ax_io.Buffers.write`/`read`/`consume`) assert `int_of_float (w1 -. w0) = 0` directly.
- Warm up once before measuring (first call may allocate caches/closures); keep the measured region to a single call or tight loop with an exact per-op delta.
- `ppx_expect` snapshots of float deltas are deterministic for `minor_words` (integer word counts), unlike wall-clock timings.

## 5. Strong vs. Weak Properties (QCheck — Hillel Wayne / John Hughes)

Never rely on a single weak property that a trivial or broken implementation could pass. For every stateful or parser module, test a conjunction of complementary properties:

1. **Oracle / Round-Trip (what it should do):** Compare results against a simple reference model, or invert serialization where the formats are symmetric (for example, `parse (serialize x) = Ok x`).
2. **Invariance (what should not change):** Verify that chunking input bytes at arbitrary boundaries (`1..N`) or reordering independent headers preserves the exact parsed output, where those transformations are valid for the module's grammar.
3. **Negative / Contrapositive (what it must never do):** Mutate valid inputs to violate limits or grammar (such as `max_header_bytes`, invalid tokens, or truncated bodies) and assert that parsing never returns `Ok`.
4. **Environment generators over `QCheck.assume`:** Generate valid and adversarial inputs directly. Avoid discarding difficult or exceptional cases with `QCheck.assume`; shape generators so their outputs satisfy the intended preconditions.
