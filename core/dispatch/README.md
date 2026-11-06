# `core/dispatch/` Box

## Purpose
Coordinates route lookup and handler execution for each incoming request.

## Owns
The matched-request dispatch sequence and coordination of middleware and handler invocation.

## Does not do
Socket I/O, HTTP parsing/serialization, route matching implementation, or user business logic.

## Inputs and outputs
`Request` → `Response`, via router lookup, middleware, and a matched handler; unmatched requests are sent to core error handling without invoking a route handler.

## Depends on / Depended on by
Depends on: `types/`, router interface, `core/app/`, `core/middleware/`, `core/error_handling/`. Depended on by: `io/` through the core entry point.

## Invariants
- A route handler runs only when the router reports a match.
- Every request reaches exactly one terminal response path.
- Dispatch does not depend on a concrete router implementation.

## Children
None; this is a module-level flow.

## Decisions
- The router result is `Match(value, params)`, `No_match`, or `Method_not_allowed(allowed_methods)`; core maps these outcomes to responses.
- Middleware wraps only matched handlers; unmatched requests go directly to `core/error_handling/`.
- Handler exceptions are caught at the `App.handle` boundary and converted by `core/error_handling/` so `io/` always receives one `Response.t`.

## Open questions
- Which `Allow` header ordering and status details should `Method_not_allowed` responses use? Deferred to `core/error_handling/` contract.
