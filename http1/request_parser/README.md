# `http1/request_parser/` Box

## Purpose
Incrementally parses an HTTP/1 request line and produces the request-line fields for the request head.

## Owns
Request-line grammar, parser state, and recognition of incomplete versus invalid input.

## Does not do
Reading bytes from I/O, parsing header fields, routing, or constructing handlers.

## Inputs and outputs
Byte chunks → parsed method, target, and version data for `types/`, `Need_more_bytes`, or a `types/error/` failure.

## Depends on / Depended on by
Depends on: `types/method/`, `types/version/`, `types/error/`. Depended on by: `http1/` request parsing orchestration.

## Invariants
- Incomplete input is not reported as malformed until the grammar establishes an error.
- Parser state can be resumed with additional bytes without losing already accepted input.
- No socket or routing knowledge is required.

## Children
None; module-level parser.

## Open questions
- What exact request-target forms are accepted in Phase 1?
- Which request-line size limit applies, and how is its error represented?
