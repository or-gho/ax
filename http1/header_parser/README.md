# `http1/header_parser/` Box

## Purpose
Parses HTTP header lines into the shared `types/headers/` representation.

## Owns
Header-line grammar, validation, and conversion of names and values to shared header data.

## Does not do
Reading from sockets, choosing application meaning for headers, or storing headers in request/response types.

## Inputs and outputs
Header bytes → ordered `Headers` entries, `Need_more_bytes`, or a `types/error/` failure.

## Depends on / Depended on by
Depends on: `types/headers/`, `types/error/`. Depended on by: `http1/request_parser/` orchestration and `http1/`.

## Invariants
- Parsed names and values preserve the order and repeated values required by `types/headers/`.
- Incomplete fields remain distinguishable from malformed fields.
- Header parsing does not interpret routing or middleware policy.

## Children
None; module-level parser.

## Open questions
- Which obsolete HTTP/1 header forms, if any, are accepted?
- What header count and aggregate-byte limits apply?
