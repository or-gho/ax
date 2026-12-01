# `router/radix/` Box

## Purpose
Provides a compressed-trie route-table implementation conforming to the router interface, with semantics identical to `router/simple/`.

## Owns
Segment-trie storage and lookup of registered method/path patterns and their generic stored values.

## Does not do
Run handlers, construct responses, modify request data, or perform socket I/O.

## Inputs and outputs
Route registrations and (`Method`, path) lookups → the interface outcomes `Match`, `No_match`, or `Method_not_allowed`.

## Depends on / Depended on by
Depends on: `router/interface/`, `router/path_pattern/`, `router/params/`, `types/method/`. Depended on by: `Ax_core.App.t`, which stores a persistent `Radix.t` snapshot as its immutable route table.

## Invariants
- Lookup conforms exactly to `router/interface/` outcomes and preserves its generic stored value type.
- Matching is outcome-identical to `Ax_router.Simple`: all path-matching routes are collected, the earliest registration wins for `Match`, and `Method_not_allowed` lists the sorted deduplicated methods of every path-matching route.
- Insert asserts the compiled pattern has unique parameter names and wildcard-only-last segment ordering; lookup asserts captured params equal the matched route's declared parameter count.

## Children
None; leaf implementation module (`router/radix.ml`).

## Decisions
- The trie is keyed by path segments, not characters: static children are name-indexed, parameter children are kept per-name (multiple `:param` spellings may coexist at one position), and wildcard routes terminate at the node they follow.
- `add` is persistent: nodes and the `t` record are immutable, `insert` path-copies, and the duplicate-registration set is an association list — a snapshot can be shared across worker domains without locks.
- Lookup gathers every matching terminal and selects by registration sequence number, reproducing `Simple`'s insertion-order semantics without relying on static-before-param precedence.

## Open questions
- None; parity with `Simple` is enforced by the `radix_simple_oracle` QCheck property in `test/test_router.ml`.
