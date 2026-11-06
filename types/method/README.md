# `types/method/` Box

**Purpose:** Defines the HTTP method type that represents request methods.

**Owns:**
- Standard HTTP methods (GET, POST, PUT, DELETE, PATCH, HEAD, OPTIONS, CONNECT, TRACE)
- Extension mechanism for unknown/custom methods

**Does not do:**
- Method validation
- Method execution logic
- Parsing method strings (that's `http1/` responsibility)

**Inputs:** Method string from HTTP request line

**Outputs:** Method type

**Depends on:** Nothing (stdlib only)

**Depended on by:** `types/request/`, `http1/`

**Invariants:**
- Standard methods must have canonical string representations
- Unknown methods must preserve original string
- Method comparison must be case-sensitive (per RFC 9110)

**Children:** None (leaf node)

**Open questions:**
- Should we use a variant type with a string constructor for unknown methods, or a separate type?
- Should we support method registration for custom methods?
