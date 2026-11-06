# `types/status/` Box

**Purpose:** Defines HTTP status codes with their reason phrases.

**Owns:**
- All standard HTTP status codes (1xx-5xx)
- Reason phrases for each status code
- Status code classification (informational, success, redirection, client error, server error)

**Does not do:**
- Status code generation
- Status code validation
- Parsing status strings (that's `http1/` responsibility)

**Inputs:** Status code integer from HTTP response

**Outputs:** Status type with code and reason phrase

**Depends on:** Nothing (stdlib only)

**Depended on by:** `types/response/`, `http1/`

**Invariants:**
- Status codes must be in valid ranges (100-599)
- Reason phrases must match RFC 9110 for standard codes
- Unknown codes must preserve original reason phrase

**Children:** None (leaf node)

**Open questions:**
- Should we use a variant type for known status codes, or a record with validation?
- Should we support custom status codes outside standard ranges?
