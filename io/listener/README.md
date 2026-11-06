# `io/listener/` Box

## Purpose
Creates listening sockets and accepts incoming connections for `io/` to manage.

## Owns
Listen/accept operations, listener configuration, and delivery of accepted socket handles to connection management.

## Does not do
HTTP parsing, routing, request dispatch, or per-connection HTTP state machines.

## Inputs and outputs
Listener configuration → accepted socket handles or platform-level I/O failures.

## Depends on / Depended on by
Depends on: platform/runtime socket facilities. Depended on by: `io/connection/`, `io/event_loop/`, `myframework/` through `io/`.

## Invariants
- Listener operations do not inspect HTTP bytes.
- Accepted sockets are transferred to connection management with a clear ownership handoff.
- Listener failures remain I/O failures, not HTTP errors.

## Children
None; module-level responsibility.

## Open questions
- Which socket options and address families are required initially?
- How are accept failures retried or surfaced?
