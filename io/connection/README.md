# `io/connection/` Box

## Purpose
Owns the lifecycle and sequential request/response state of one accepted connection.

## Owns
Connection state, keep-alive decisions, resource cleanup, and coordination of parse, core dispatch, serialization, and writes.

## Does not do
Parsing HTTP syntax, deciding HTTP request meaning, implementing route dispatch, or running handler logic itself.

## Inputs and outputs
Accepted socket and byte operations → completed `Request` values passed to core, response bytes written through `http1/`, and eventual connection closure.

## Depends on / Depended on by
Depends on: `io/listener/`, `io/buffers/`, `io/event_loop/`, `io/timeouts/`, `http1/` parse/serialize entries, and `core/` request entry point. Depended on by: `io/` orchestration.

## Invariants
- Phase 1 handles one request/response at a time per connection; no pipelining.
- Parser `Need_more_bytes` causes additional byte acquisition, not HTTP interpretation.
- Socket and connection resources are released on closure and terminal failures.

## Children
None; per-connection state machine.

## Open questions
- What exact parse/serialize/core entry signatures and error outcomes are used?
- Which HTTP-level conditions signal keep-alive completion versus connection closure, given only the parent specs?
- How is orderly shutdown coordinated with active connections?
