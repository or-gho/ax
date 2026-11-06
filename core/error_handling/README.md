# `core/error_handling/` Box

## Purpose
Converts failures encountered during dispatch into the single response returned for a request.

## Owns
Classification of core-visible failures and mapping them to `Response` values.

## Does not do
Defining shared error data (owned by `types/error/`), parsing/serialization, socket I/O, or retrying user handlers.

## Inputs and outputs
A cross-boundary error from `types/error/` or a core handler/router failure → one `Response` from `types/`.

## Depends on / Depended on by
Depends on: `types/error/`, `types/response/`, `types/status/`. Depended on by: `core/dispatch/`, `core/` entry point.

## Invariants
- Every failure handled here yields exactly one response.
- Body-limit errors from `types/error/` map to status 413.
- Error mapping does not require knowledge of HTTP wire bytes.
- Internal failure details are not exposed to clients unless explicitly deemed safe.

## Children
None; this is a module-level policy.

## Open questions
- Which other error kinds map to client responses, and which become internal server errors?
- How are handler exceptions/effects represented as `types/error/` values?
- Should error responses include diagnostic details outside development mode?
