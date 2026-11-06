# `core/context/` Box

## Purpose
Defines the per-request context passed to handlers.

## Owns
Context lifetime, request and route data access, and typed per-request state access.

## Does not do
Socket or connection state, HTTP parsing, routing decisions, or user handler execution.

## Inputs and outputs
A `Request`, matched route parameters, and middleware-provided typed state → one context value passed to the handler; the handler produces the `Response`.

## Depends on / Depended on by
Depends on: `types/`, `router/` interface for route parameter bindings. Depended on by: `core/handler/`, `core/middleware/`, `extract/`.

## Invariants
- Context lifetime is limited to one request.
- Context does not expose socket or wire-format details.
- State values cannot be read under an incompatible type.

## Children
None; this is a module-level design decision.

## Decisions
- The context-based handler style and typed key-value store are selected by `core/README.md`.
- `Context.t` is persistent/immutable: request data and route params are fixed at creation, and `set` returns a new context with updated typed state.
- Route params use the name-to-string bindings owned by `router/interface/`; context does not re-parse or rematch the path.

## Open questions
- Which context values can be `local` under OxCaml modes?
