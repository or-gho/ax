# `router/params/` Box

## Purpose
Defines helper behavior for constructing and looking up path parameters; the public parameter type is owned by `router/interface/`.

## Owns
Parameter construction and lookup operations over the interface-owned name-to-string bindings.

## Does not do
Query/header extraction, body decoding, route matching policy, or handler execution.

## Inputs and outputs
Captured named path segments → parameter bindings using the type defined by `router/interface/`.

## Depends on / Depended on by
Depends on: `router/interface/` (for the parameter type), `router/path_pattern/`. Depended on by: `router/simple/`; `core/` consumes bindings through the router contract.

## Invariants
- Parameters are present only for a successful route match.
- Names and values preserve the mapping produced by the matched pattern.
- The public parameter type is not redefined here.
- Router parameters remain distinct from query parameters.

## Children
None; module-level data contract.

## Open questions
- Are parameter names unique by construction, and how are duplicate names handled?
- Is parameter lookup ordered, map-based, or both?
