# `types/error/` Box

**Purpose:** Defines error types that can cross box boundaries.

**Owns:**
- Error type hierarchy
- Error kinds (malformed request, timeout, body too large, etc.)
- Body-limit failures carrying the configured limit and an optional declared size
- Error metadata (message, source box, etc.)

**Does not do:**
- Error handling logic
- Error recovery
- Error reporting

**Inputs:** Error condition from any box

**Outputs:** Error type that can be propagated across boundaries

**Depends on:** Nothing (stdlib only)

**Depended on by:** `http1/`, `io/`, `core/`, `middleware/`

**Invariants:**
- Errors must be immutable
- Errors must have a clear kind/classification
- A body-limit failure is distinguishable from malformed framing, always carries the configured `limit`, and carries optional `declared` only when the request declared one; it never claims an unobserved total
- Errors must be serializable for logging

**Decisions:**
- The body-limit error carries the configured `limit` and an optional `declared` size only when declared by the request. It never claims an unobserved total. `http1/` owns detection and `core/error_handling/` maps it to 413.
- Reason: this preserves accurate shared boundary data while keeping detection and HTTP response policy in their owning boxes.

**Children:** None (leaf node)

**Open questions:**
- Should we use a variant type for error kinds, or a more extensible representation?
- Should errors carry stack traces or other debugging information?
- Should we distinguish between client errors (4xx) and server errors (5xx) at this level?
