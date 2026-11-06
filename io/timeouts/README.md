# `io/timeouts/` Box

## Purpose
Tracks deadlines for socket and connection operations and reports expiration to connection management.

## Owns
Timeout categories, deadline tracking, expiration signaling, and timeout configuration at the I/O layer.

## Does not do
HTTP parsing, mapping errors to HTTP responses, or retrying handlers.

## Inputs and outputs
Configured timeout values and operation progress → deadline state and timeout events for `io/connection/`.

## Depends on / Depended on by
Depends on: selected runtime clock/timer facilities. Depended on by: `io/event_loop/`, `io/connection/`.

## Invariants
- Expired operations are signaled without directly making HTTP-semantic decisions.
- Timeout handling does not bypass connection resource cleanup.
- Timeout failures remain distinguishable from HTTP parse errors.

## Children
None; module-level deadline handling.

## Open questions
- Which timeout categories are required (accept, read, write, idle, total request)?
- What defaults and configuration scopes apply?
- What shared error value, if any, represents timeout across the I/O boundary?
