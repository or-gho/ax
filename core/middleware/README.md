# `core/middleware/` Box

## Purpose
Defines the core middleware contract and composition order around request handlers.

## Owns
Middleware signature, registration/composition behavior, and request/response wrapping semantics.

## Does not do
Concrete middleware features (such as CORS or logging), socket I/O, routing implementation, or handler business logic.

## Inputs and outputs
A handler → a handler with the same externally visible request/response behavior, with failures propagated to core error handling.

## Depends on / Depended on by
Depends on: `core/handler/`, `core/context/`, `types/`. Depended on by: `core/app/`, `core/dispatch/`, `middleware/` libraries.

## Invariants
- Middleware is applied in registration order on the way in and reverse order on the way out.
- Wrapping does not silently discard a handler response or failure.
- Middleware composition preserves the handler contract.

## Children
None; this is a module-level design decision.

## Decisions
- Middleware shape is `handler -> handler`; no explicit `next` argument is exposed to wrappers.
- `chain` composes wrappers so the first registered middleware runs outermost on entry and innermost on exit.
- Middleware wraps the matched handler after route lookup so `Context.t` can carry route params; unmatched requests are handled by `core/error_handling/` without invoking user middleware.

## Open questions
- How are middleware failures represented and converted to responses? Proposal: wrappers return `Types.Response.t` directly, so failures are response values rather than a separate channel.
