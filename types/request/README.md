# `types/request/` Box

**Purpose:** Defines the Request type containing method, target, version, headers, and body.

**Owns:**
- Request type definition
- Target type (path and query string)
- Request construction from components

**Does not do:**
- Request parsing (that's `http1/` responsibility)
- Request validation
- Request routing

**Inputs:** Method, target, version, headers, body

**Outputs:** Request type

**Depends on:**
- `types/method/`
- `types/version/`
- `types/headers/`
- `types/body/`

**Depended on by:** `http1/`, `core/`, `router/`, `extract/`

**Invariants:**
- Request must always have a method
- Request must always have a target
- Request must always have a version
- Request must always have headers (possibly empty)
- Request must always have a body (possibly empty)

**Children:** None (leaf node)

**Open questions:**
- Should target be split into path and query components, or kept as a single string?
- Should we support request validation at construction time?
