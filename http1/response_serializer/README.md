# `http1/response_serializer/` Box

## Purpose
Serializes a shared `Response` into HTTP/1 response bytes.

## Owns
Status-line, header, and body framing serialization.

## Does not do
Socket writes, response generation, route decisions, or modifying the response to apply application policy.

## Inputs and outputs
`Response` from `types/` → output byte sequence for `io/`.

## Depends on / Depended on by
Depends on: `types/response/`, `types/status/`, `types/version/`, `types/headers/`, `types/body/`, `types/error/`. Depended on by: `http1/`, `io/` through `http1/`.

## Invariants
- Output bytes represent the supplied response without changing its semantic status, headers, or body.
- Framing is valid for the selected HTTP version and response fields.
- Serialization failures are typed boundary errors, not socket failures.

## Children
None; module-level serializer.

## Open questions
- Which response body framing is selected when no Content-Length is supplied?
- Which status codes suppress response bodies under this framework's policy?
