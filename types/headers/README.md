# `types/headers/` Box

**Purpose:** Defines the header collection type with case-insensitive lookup.

**Owns:**
- Header name type
- Header value type
- Header collection type (multimap: name -> list of values)
- Case-insensitive comparison for header names

**Does not do:**
- Header parsing from strings (that's `http1/` responsibility)
- Header serialization to strings (that's `http1/` responsibility)
- Header validation

**Inputs:** List of (name, value) pairs

**Outputs:** Headers type with efficient lookup

**Depends on:** Nothing (stdlib only)

**Depended on by:** `types/request/`, `types/response/`, `http1/`, `extract/`

**Invariants:**
- Header names must compare case-insensitively
- Header values must preserve order of appearance
- Header names must be valid ASCII tokens
- Duplicate header names must be allowed

**Children:** None (leaf node)

**Open questions:**
- Should we use a known-header ADT for common headers (Content-Type, Content-Length, etc.) plus string fallback, or pure strings?
- Should we support header iteration in insertion order?
- What's the optimal data structure for efficient lookup and iteration?
