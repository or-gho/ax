# `io/event_loop/` Box

## Purpose
Schedules socket readiness and suspended work so connections progress without blocking the whole server.

## Owns
Readiness/event scheduling, task resumption, and installation of the effect handler required by direct-style handlers.

## Does not do
HTTP parsing or interpretation, route dispatch, middleware execution, or user business logic.

## Inputs and outputs
I/O readiness and suspended operations → resumed connection work and completed I/O operations.

## Depends on / Depended on by
Depends on: selected platform/runtime event facilities and `io/timeouts/`. Depended on by: `io/listener/`, `io/connection/`, `io/buffers/`.

## Invariants
- Blocking work for one connection must not stall unrelated event-loop work.
- Suspended handlers resume through the effect mechanism owned by `io/`, not through a promise API in `core/`.
- Scheduling preserves each connection's sequential request/response order in Phase 1.

## Children
None; module-level scheduler.

## Open questions
- Which OCaml 5 effect and runtime scheduling mechanism is selected?
- How are cancellation and server shutdown propagated to suspended operations?
- What fairness guarantees apply between connections?
