# `router/simple/` Box

## Purpose
Provides an initial route-table implementation conforming to the router interface.

## Owns
Storage and lookup of registered method/path patterns and their generic stored values.

## Does not do
Run handlers, construct responses, modify request data, or perform socket I/O.

## Inputs and outputs
Route registrations and (`Method`, path) lookups → the interface outcomes `Match`, `No_match`, or `Method_not_allowed`.

## Depends on / Depended on by
Depends on: `router/interface/`, `router/path_pattern/`, `types/method/`. Depended on by: application assembly through the router interface.

## Invariants
- Lookup conforms exactly to `router/interface/` outcomes and preserves its generic stored value type.
- Matching results are deterministic for a fixed registration set.
- No concrete implementation detail leaks into `core/`.

## Children
None; initial module implementation.

## Open questions
- What data structure is appropriate for the initial route table?
- What registration collision policy should be used?
