---
name: code-audit
description: Static-analysis-style audit of changed code to eliminate AI code bloat, verify abstraction quality, enforce idiomatic OCaml, and prune redundant tests.
---

# Code Audit (Anti-Bloat & Abstraction Quality)

Run this audit on every box before marking it complete and before starting the next descent level. Audit only the files owned by the current box plus its paired tests.

## 1. Abstraction Quality Gates
- **BLOCKER** — No pass-through wrappers: functions or modules that merely forward arguments without enforcing an invariant or changing the mental model must be deleted or merged into their caller.
- **BLOCKER** — No speculative generalization: no unused functors, polymorphic variants, GADTs, or extension points that the box `README.md` does not require.
- **BLOCKER** — Make illegal states unrepresentable: never pass raw `string`/`int` across a boundary where a constrained abstract type exists (e.g., `Types.Method.t`, `Types.Status.t`, `Ax_router.Params.t`).
- **SIMPLIFY** — `.mli` self-sufficiency: a reviewer must be able to understand every contract and invariant from the `.mli` alone, without reading the `.ml`.

## 2. Idiomatic OCaml & Anti-Bloat Rules

- **SIMPLIFY** — Prefer `Option`/`Result` combinators (`Option.map`, `Result.bind`, `let*`, `let+`) when they improve clarity. Explicit pattern matching is equally valid when it makes control flow clearer.
- **SIMPLIFY** — Prefer `Stdlib` (`String`, `Bytes`, `List`, `Seq`, `Buffer`, `Format`) over unnecessary hand-written abstractions. Explicit loops are valid, especially in measured hot paths where they improve allocation or performance.
- **GUIDELINE** — Prefer functions under 40 lines, but this is not a hard limit. Keep cohesive algorithms together when splitting them would introduce unnecessary helpers, indirection, state plumbing, or obscure control flow. Do not split functions merely to satisfy a line count.
- **BLOCKER** — Zero dead code, unused helpers, or no-op stubs.
- **NIT** — Comments explain why and invariants, never what the syntax already says.

## 2.1 Structural & Performance Preservation

- **BLOCKER** — Preserve the existing box boundaries, module ownership, and dependency direction unless the task explicitly requires changing them.
- **BLOCKER** — Do not restructure measured hot paths solely for stylistic compliance. Avoid unnecessary helper extraction, closure creation, intermediate data structures, and abstraction layers.
- **REQUIRE** — When changing a measured hot path, compare before/after allocation and benchmark results under equivalent conditions. Investigate regressions rather than accepting them as stylistic trade-offs.
- **GUIDELINE** — Prefer the smallest change that satisfies the box contract. Do not reorganize unrelated code or repeatedly move logic between modules during an implementation task.

## 3. OxCaml Readability Gate
- **BLOCKER** — No unboxed OxCaml layouts (`int16#`, `int#`, `char#`, `#{...}` records, `@ local` annotations) may appear in public signatures: `lib/ax.mli`, `lib/ax.ml`, or any `.mli` that ships in the `ax` package API surface. Unboxed layouts stay inside `.ml` files behind abstract types (see `.agents/skills/oxcaml-idioms/SKILL.md` §2.1).
- **SIMPLIFY** — No redundant `@ local` / `stack_` / `exclave_` annotations on cold setup paths (`App.get`, `Config.validate`, route registration, startup wiring). `@ local` is reserved for proven hot seams in `http1/` and `io/` loops.
- **BLOCKER** — Every function annotated `[@zero_alloc]` must be covered by `-zero-alloc-check` in its library's `dune` file; removing the annotation without removing the flag (or vice versa) is an audit failure.

## 4. Anti-Bloat Test Rules
- **SIMPLIFY** — Collapse repetitive tests hitting the same branch into table-driven `ppx_expect` loops or `QCheck.Test.check_exn` properties instead of near-duplicate cases.

## 5. Audit Receipt
Every audit must conclude with a compact receipt:

```
Audit receipt — <box>
- Deleted / Inlined: <items or none>
- Simplified: <items or none>
- Remaining Blockers: <items or none>
```
