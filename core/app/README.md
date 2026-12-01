# `core/app/` Box

## Purpose
Defines application assembly and route registration independently of server startup.

## Owns
Application configuration, route registration calls, and the association between routes, handlers, and core middleware.

## Does not do
Listening or server lifecycle, socket I/O, HTTP parsing, or a router implementation.

## Inputs and outputs
User route and middleware registrations → an application value ready for dispatch and top-level server wiring.

## Depends on / Depended on by
Depends on: `types/`, `core/handler/`, `core/middleware/`, router interface. Depended on by: `core/dispatch/`, `lib/` (`ax`).

## Invariants
- Registered handlers obey one consistent handler contract.
- Application assembly does not depend on a concrete router implementation.
- Route registration does not execute handlers.

## Children
None; this is a module-level design area.

## Decisions
- Router dependency form is a first-class module selected at app creation (`?router:(module Ax_router.S)`), allowing implementations to be swapped without functors.
- Middleware is registered globally on the app with `use`; it wraps matched handlers in registration order.
- Minimal app construction is `App.create ?router ()`; routes are added with `get`/`post`/`put`/`delete`/`route`.

## Open questions
- None for Phase 1; per-route middleware can be added later without changing the global `use` contract.
