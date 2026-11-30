# Agent Operating Rules — `ax` Web Framework

## 1. Architecture & Descent Discipline
- **Single-Level Descent:** Hold only one box level in context at a time. Never implement a child box until its parent `README.md` spec and `.mli` contract are complete.
- **Strict Boundary Rules:**
  1. `http1/` knows nothing about sockets or routing.
  2. `core/` knows nothing about sockets or wire formats.
  3. `io/` knows nothing about routing or middleware.
  4. Only `myframework/` wires `io/` and `core/` together.
- **Dependency Direction:** `myframework → io, core`; `io → http1, core`; `core → router.mli, types/, http1 types`; `middleware → core`. Never introduce cycles.

## 2. Mandatory Build Order (Top-Down Contracts)
Before writing low-level `.ml` implementations, execute in this exact order:
1. **High-Level API First:** Review and finalize the top-level user ergonomics (`myframework/`, `core/handler`, `core/context`, `extract/`, `middleware/`).
2. **Paired Contracts Second:** Write `.mli` interfaces and paired `assert` airlocks across every box seam (see `.agents/skills/paired-contracts/SKILL.md`).
3. **Low-Level Implementation Third:** Implement leaf boxes (`types/`, `http1/`, `router/`, `io/`) against the contracts.
4. **Verify Last:** Write `ppx_expect` snapshot tests and `QCheck` property tests for every box (see `.agents/skills/ocaml-testing/SKILL.md`).

## 3. Referenced Skills
- `.agents/skills/paired-contracts/SKILL.md` — How to write two-sided contracts across module boundaries.
- `.agents/skills/ocaml-testing/SKILL.md` — How to write `ppx_expect` and `QCheck` suites in `test/`.
- `.agents/skills/layer-descent/SKILL.md` — Checklist for descending into remaining boxes (`extract/`, `middleware/`, `myframework/`).
- `.agents/skills/code-audit/SKILL.md` — Anti-bloat and abstraction-quality audit required before each box is marked complete.
- `.agents/skills/oxcaml-idioms/SKILL.md` — Idiomatic OxCaml syntax, unboxed layouts, `@ local`/`exclave_` modes, and `[@zero_alloc]` verification rules (oxcaml workspace only).
