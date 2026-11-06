# `router/interface/` Box

## Purpose
Defines a generic router contract that stores values without knowing their meaning or exposing an implementation.

## Owns
A polymorphic router type (`'h t`), route registration and lookup operations, the path parameter bindings type, and the three lookup outcomes.

## Does not do
Run handlers, construct HTTP responses, parse headers/bodies, or depend on a concrete router.

## Inputs and outputs
`'h t`, `Method`, pattern, and stored `'h` value → updated router; (`Method`, path) lookup → `Match(value, params)`, `No_match`, or `Method_not_allowed(allowed_methods)`.

## Depends on / Depended on by
Depends on: `types/method/` and stdlib only. Depended on by: `core/`, `router/simple/`, `router/params/`.

## Invariants
- Lookup distinguishes no matching path from a path that exists for other methods.
- The router returns data only; core maps outcomes to responses.
- The interface is generic in stored value type and never names or depends on `core/handler/`.
- Path parameters are owned here as name-to-string bindings.
- Implementations conform to the same registration and lookup contract.

## Children
None; this is the leaf contract.

## Decisions
- `type 'h t` stores values of any type `'h`; registration and lookup preserve that type.
- Lookup returns `Match(value, params)`, `No_match`, or `Method_not_allowed(allowed_methods)`.

## Open questions
- What exact type represents allowed methods, including ordering?
- How are duplicate route registrations reported?
