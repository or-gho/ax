# `http1/limits/` Box

## Purpose
Defines and applies HTTP parsing and request-body size limits.

## Owns
Limit values and checks for request-line, header, and body parsing limits.

## Does not do
Socket buffering, response mapping, or defining shared error payloads.

## Inputs and outputs
Configured limits and observed/declared sizes → allow/limit-exceeded result using the corresponding `types/error/` error.

## Depends on / Depended on by
Depends on: `types/error/`. Depended on by: `http1/request_parser/`, `http1/header_parser/`, `http1/body_reader/`, and `core/error_handling/` indirectly through the shared error contract.

## Invariants
- A body-limit failure always carries the configured limit.
- It carries an optional declared size only when the request declared one; it never claims an unobserved total.
- Detection occurs in `http1/`; conversion to HTTP 413 is owned by `core/error_handling/`.

## Children
None; module-level policy and checks.

## Open questions
- What default limits apply to request-line length, header count, aggregate header bytes, and body bytes?
- How are limits configured or disabled by the application?
