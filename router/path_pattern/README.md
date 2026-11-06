# `router/path_pattern/` Box

## Purpose
Defines route path patterns and their matching semantics.

## Owns
Pattern representation, matching precedence, and extraction of named path segments from a path.

## Does not do
Method dispatch, handler execution, response construction, or HTTP parsing.

## Inputs and outputs
Route pattern and request path → match/no-match and path parameter values.

## Depends on / Depended on by
Depends on: `types/` request-target data. Depended on by: `router/simple/`, `router/params/`.

## Invariants
- Matching is deterministic.
- Captured parameters correspond to the same path segments that matched.
- The pattern layer does not decide HTTP method outcomes.

## Children
None; module-level pattern contract.

## Open questions
- What pattern syntax is supported (literal segments, named parameters, wildcards)?
- What precedence applies when multiple patterns match?
- Are trailing slashes significant?
