# `types/body/` Box

**Purpose:** Defines how bytes reach or leave a handler.

**Owns:**
- Body representation (buffered content)
- Body length information
- Body consumption tracking

**Does not do:**
- Body parsing (that's `http1/` responsibility)
- Body serialization (that's `http1/` responsibility)
- Body streaming (Phase 1: buffered only)

**Inputs:** Raw bytes from request, or bytes to be written to response

**Outputs:** Body type that can be read once

**Depends on:** Nothing (stdlib only)

**Depended on by:** `types/request/`, `types/response/`, `http1/`, `extract/`

**Invariants:**
- Body must be consumed at most once
- Body length must be known or determinable
- Body must be immutable after construction

**Children:** None (leaf node)

**Open questions:**
- For Phase 1, should we use a simple string type, or a more structured type that can support streaming later?
- Should we track whether the body has been consumed?
- What's the maximum body size we should support?
