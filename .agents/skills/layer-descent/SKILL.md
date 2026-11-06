---
name: layer-descent
description: Checklist and boundary rules for descending into remaining un-descended boxes (extract/, middleware/, myframework/) in ax.
---

# Single-Level Layer Descent Checklist

Follow this protocol whenever descending into an un-descended box (`extract/`, `middleware/`, `myframework/`). Hold only the target box and its immediate `.mli` boundary contracts in context.

## 1. Pre-Descent Gate
1. Confirm the parent box's `README.md` and dependency arrows are unambiguous.
2. Verify that every dependency of the target box already has a completed `README.md` spec (e.g., `core/` for `middleware/`; `types/` and `core/context` for `extract/`; `io/` and `core/` for `myframework/`).
3. Do not inspect or modify sibling boxes' internal `.ml` files during descent.

## 2. Box-Specific Descent Rules

### `extract/` (Typed Request Data Access)
- **Responsibility:** Parse and validate typed values from `Context.t` / `Request.t` (path params, query strings, headers, cookies, JSON bodies).
- **Forbidden:** Route matching, mutating global state, or constructing HTTP `Response.t` values directly (return `( 'a, Extract_error.t ) result` instead).
- **Deliverables:** `README.md` breakdown of child modules (`params`, `query`, `headers`, `cookies`, `json`, `combinators`) and `.mli` signatures with paired contracts on required vs. optional fields.

### `middleware/` (Composable Handler Wrappers)
- **Responsibility:** Independent `handler -> handler` wrappers (`logger`, `cors`, `auth`, `compress`, `request_id`).
- **Forbidden:** Depending on another middleware library, depending on `io/` or `http1/`, or hardcoding router internals.
- **Deliverables:** `README.md` defining each middleware's config record, execution order expectations (pre-handler vs. post-handler), and separate `dune` library stanzas per middleware.

### `myframework/` (Public Entry Point & Wiring)
- **Responsibility:** Re-export the cohesive user-facing API (`App`, `Context`, `Extract`, `Middleware`, `Response`, `Status`) and wire `io/` to `core/` on server start.
- **Forbidden:** Implementing parsing, routing, middleware logic, or socket management of its own.
- **Deliverables:** `README.md` specifying the exact top-level module layout, server lifecycle (`run`, graceful shutdown hooks), and zero-logic glue contract.

## 3. Completion Exit Criteria
A box is marked **Descended** only when:
1. Its `README.md` lists every child module with explicit **Does / Never does / In → Out** boundaries.
2. Its `.mli` interfaces compile cleanly against `types/` and `core/` with documented pre/postconditions.
3. Paired `assert` airlocks are specified for every boundary it crosses.
