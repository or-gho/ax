# `http1/body_reader/` Box

## Purpose
Consumes request-body framing incrementally and yields the buffered body defined by `types/body/`.

## Owns
Content-Length and chunked framing state, body byte accumulation, and detection of body-limit violations.

## Does not do
Socket reads, application-level body decoding, JSON extraction, or choosing error responses.

## Inputs and outputs
Byte chunks plus parsed framing metadata → completed `Body`, `Need_more_bytes`, or a `types/error/` failure.

## Depends on / Depended on by
Depends on: `types/body/`, `types/error/`, `http1/limits/`. Depended on by: `http1/` request parsing orchestration and `io/` through `http1/`.

## Invariants
- Framing is checked before bytes are accepted as a complete body.
- A body-limit failure uses the shared contract: configured limit always, declared size only if declared, never an unobserved total.
- The body is delivered according to the at-most-once consumption invariant in `types/body/`.

## Children
None; module-level reader.

## Open questions
- How are conflicting or invalid Content-Length and Transfer-Encoding fields classified?
- What buffering strategy bounds memory while honoring the Phase 1 buffered-body decision?
