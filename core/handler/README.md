# `core/handler/` Box

## Purpose
Defines how core invokes user code for a matched request.

## Owns
Handler signature, invocation semantics, and the example comparisons needed to choose between plain-request and context-based handlers.

## Does not do
Routing, socket I/O, HTTP parsing/serialization, or the middleware composition policy.

## Inputs and outputs
A per-request context containing the `Request`, matched route parameters, and typed middleware state → a `Response` or handler failure.

## Depends on / Depended on by
Depends on: `types/`, `core/context/`. Depended on by: `core/middleware/`, `core/app/`, `core/dispatch/`, `middleware/` libraries, `myframework/`.

## Invariants
- User code is invoked only after a route matches.
- Handler failures are propagated to core error handling and do not escape as uncaught exceptions.
- Handlers receive the selected context value; middleware and extractor APIs operate consistently with it.

## Children
None; this is a module-level design decision.

## Decisions
- Use context-based handlers, passing one per-request context with request data, route parameters, and typed middleware state. This avoids separate handler arguments or separate state lookup for common JSON endpoints; direct side-by-side example files were not present when this choice was made.
- Use direct style; suspension is handled below core by `io/`.
- The Phase 1 handler signature is `Context.t -> Types.Response.t`; there is no separate handler failure channel. Handler exceptions are caught by `App.handle` and converted to responses.

## Open questions
- Which handler values, if any, can be `local` under OxCaml modes?
