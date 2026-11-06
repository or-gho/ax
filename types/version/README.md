# `types/version/` Box

**Purpose:** Defines the HTTP version type.

**Owns:**
- HTTP/1.0 representation
- HTTP/1.1 representation

**Does not do:**
- Version negotiation
- Version-specific behavior
- Parsing version strings (that's `http1/` responsibility)

**Inputs:** Version string from HTTP request/response

**Outputs:** Version type

**Depends on:** Nothing (stdlib only)

**Depended on by:** `types/request/`, `types/response/`, `http1/`

**Invariants:**
- Only HTTP/1.0 and HTTP/1.1 are valid for this framework
- Version must be immutable

**Children:** None (leaf node)

**Open questions:**
- Should we support HTTP/2 or HTTP/3 in the future?
- Should we use a simple variant type or a more extensible representation?
