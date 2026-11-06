# `io/buffers/` Box

## Purpose
Manages byte storage used to transfer data between sockets and HTTP parser/serializer interfaces.

## Owns
Input/output buffer lifecycle, refill/drain operations, and buffer ownership across asynchronous or suspended I/O.

## Does not do
HTTP parsing, body semantics, routing, or choosing protocol limits.

## Inputs and outputs
Socket reads and serialized output bytes → buffered byte sequences supplied to `http1/` or written to sockets.

## Depends on / Depended on by
Depends on: platform/runtime byte and I/O facilities. Depended on by: `io/connection/`, `io/event_loop/`.

## Invariants
- Buffer operations preserve byte order and do not silently drop or duplicate bytes.
- Buffer ownership and lifetime are explicit across suspension/resumption.
- Buffer limits do not override HTTP size-limit policy owned by `http1/`.

## Children
None; module-level resource management.

## Open questions
- What buffer sizes and growth strategy are appropriate?
- Are buffers pooled, per-connection, or both?
- How is backpressure surfaced to connection management?
