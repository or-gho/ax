---
name: layer-descent
description: Checklist and boundary rules for descending into remaining un-descended boxes (extract/, middleware/) in ax.
---

# Single-Level Layer Descent Checklist

Follow this protocol whenever descending into an un-descended box (`extract/`, `middleware/`). Hold only the target box and its immediate `.mli` boundary contracts in context.

## 1. Pre-Descent Gate
1. Confirm the parent box's `README.md` and dependency arrows are unambiguous.
2. Verify that every dependency of the target box has a stable, understood public contract—documented in its `README.md`, `.mli`, or both (e.g., `core/` for `middleware/`; `types/` and `core/context` for `extract/`).
3. Reading sibling boxes' public `.mli` files, `README.md`s, and relevant tests is encouraged to understand their contracts. Do not inspect or modify sibling boxes' internal `.ml` files during normal descent; go beyond this only when the task explicitly requires it or a concrete dependency blocker makes it unavoidable, and explain why.

## 2. Box-Specific Descent Rules

### `extract/` (Typed Request Data Access)
- **Responsibility:** Parse and validate typed values from `Context.t` / `Request.t` (path params, query strings, headers, cookies, JSON bodies).
- **Forbidden:** Route matching, mutating global state, or constructing HTTP `Response.t` values directly (return `( 'a, Extract_error.t ) result` instead).
- **Deliverables:** `README.md` breakdown of suggested child modules (`params`, `query`, `headers`, `cookies`, `json`, `combinators`)—a suggested decomposition, not a mandatory inventory; do not create trivial or empty modules just to match it—and `.mli` signatures with paired contracts on required vs. optional fields.

### `middleware/` (Composable Handler Wrappers)
- **Responsibility:** Independent `handler -> handler` wrappers (`logger`, `cors`, `auth`, `compress`, `request_id`).
- **Forbidden:** Depending on another middleware library, depending on `io/` or `http1/`, or hardcoding router internals.
- **Deliverables:** `README.md` defining each middleware's config record and execution order expectations (pre-handler vs. post-handler), plus `dune` library boundaries. Create independent library stanzas only when they provide meaningful dependency isolation, independent consumption, or packaging value—do not split libraries merely for structural neatness.

## 3. Completion Exit Criteria
A box is marked **Descended** only when its implementation, public interface, dependency direction, relevant tests, and documented boundaries all agree—`README.md` documentation alone is insufficient:
1. Its `README.md` lists every child module with explicit **Does / Never does / In → Out** boundaries.
2. Its `.mli` interfaces compile correctly together with their implementations and dependencies, with documented pre/postconditions.
3. Paired `assert` airlocks are specified for every boundary it crosses.
