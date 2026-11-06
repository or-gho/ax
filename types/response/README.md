# `types/response/` Box

**Purpose:** Defines the Response type containing status, headers, and body.

**Owns:**
- Response type definition
- Response construction from components

**Does not do:**
- Response serialization (that's `http1/` responsibility)
- Response generation
- Response sending

**Inputs:** Status, headers, body

**Outputs:** Response type

**Depends on:**
- `types/status/`
- `types/headers/`
- `types/body/`

**Depended on by:** `http1/`, `core/`, `middleware/`

**Invariants:**
- Response must always have a status
- Response must always have headers (possibly empty)
- Response must always have a body (possibly empty)

**Children:** None (leaf node)

**Open questions:**
- Should we support response builders for convenience?
- Should we validate response construction (e.g., Content-Length matches body length)?
