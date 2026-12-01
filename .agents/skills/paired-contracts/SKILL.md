---
name: paired-contracts
description: Enforce TigerBeetle-style two-sided contracts across every box boundary in ax.
---

# Paired Contracts ("It Takes Two to Contract")

Every cross-box boundary in `ax` is an **airlock** between two independent parties. Never rely on a single assertion or only a type signature when an invariant spans two boxes.

## Rules for Every Boundary Seam
1. **Types First, Assertions Second:** Encode impossible states out of `.mli` types (`Types.Method.t`, `Types.Status.t`, `Ax_router.Params.t`), then add runtime `assert` pairs for value-level invariants.
2. **Caller + Callee Assertion Pairs:**
   - **Definition site (callee):** Assert preconditions on inputs at entry and postconditions on return values right before returning.
   - **Call site (caller):** Do not blindly trust the callee. Assert the caller's view of the postcondition immediately after the call using local vocabulary.
3. **Dual-Path Equivalence:** Where two paths reach the same state (e.g., `http1` streaming chunked body vs. `Content-Length` body, or `router/simple` vs. a future radix router), assert identical canonical output on both paths.

## Concrete Seam Examples for `ax`
- **`io` ↔ `http1` (Buffer & Framing Airlock):**
  - `http1` (`definition`): `assert (Bytes.length buf >= off + len)` on entry; `assert (consumed <= len)` on return.
  - `io` (`call site`): `assert (consumed >= 0 && consumed <= unread_bytes)` immediately after `Ax_http1.Request_parser.feed`.
- **`router` ↔ `core` (Param Extraction Airlock):**
  - `router` (`definition`): Assert returned `Params.t` keys match the compiled `path_pattern` parameter count.
  - `core` (`call site`): Assert matched handler receives a `Context.t` whose route params are non-empty whenever the matched route declares parameters.
- **`core` ↔ `http1` (Response Serialization Airlock):**
  - `core` (`definition`): Assert status code is valid (`100..599`) and `Content-Length` (if set) matches fixed body byte length.
  - `http1` (`call site`): Assert serialized header block ends with `\r\n\r\n` before handing bytes to `io`.
