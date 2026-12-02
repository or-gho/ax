---
name: paired-contracts
description: Enforce TigerBeetle-style two-sided contracts across every box boundary in ax.
---

# Paired Contracts ("It Takes Two to Contract")

Every cross-box boundary in `ax` is an **airlock** between two independent parties. Never rely on a single assertion or only a type signature when an invariant spans two boxes.

Keep the enforcement mechanisms distinct:
- **Types** encode states that cannot be represented at all.
- **`assert`** verifies meaningful internal invariants and trusted preconditions/postconditions inside the code.
- **Validation** parses and checks untrusted external input through normal error-handling paths.
- **Tests** (unit, `ppx_expect`, QCheck) verify behavior and equivalence across the system.

Assertions are never a substitute for validating untrusted input: invalid client or network data must follow normal parsing/validation and error paths, not trip an `assert`.

## Rules for Every Boundary Seam
1. **Types First, Invariants Documented:** Encode impossible states out of `.mli` types (`Types.Method.t`, `Types.Status.t`, `Ax_router.Params.t`), then guard value-level invariants with assertions where appropriate. Types cannot express every invariant—buffer lifetimes, ownership, mutation rules, ordering, and resource constraints—so document those in the `.mli` and protect them explicitly.
2. **Callee Invariants, Caller Verification:**
   - **Definition site (callee):** Assert preconditions on inputs at entry and postconditions on return values right before returning. The callee owns its meaningful internal invariants.
   - **Call site (caller):** Do not require duplicate assertions at every call boundary, and do not blindly trust the callee either. Add a caller-side assertion only when it checks an independent assumption, verifies a boundary guarantee the caller relies on, or protects against a broken dependency. Avoid checks that merely duplicate an already-established guarantee.
   - **Hot paths:** Avoid redundant runtime checks that add measurable overhead to performance-sensitive paths. Preserve checks that protect important invariants; measure before removing or duplicating them.
3. **Dual-Path Equivalence:** Where two paths reach the same state (e.g., `http1` streaming chunked body vs. `Content-Length` body, or `router/simple` vs. a future radix router), verify identical canonical output on both paths primarily through shared tests and property tests. Runtime assertions are appropriate only when a specific runtime invariant needs protection.

## Concrete Seam Examples for `ax`

The following illustrate the kind of valid invariants each seam should document and enforce—adapt them to the actual boundary rather than copying them verbatim.
- **`io` ↔ `http1` (Buffer & Framing Airlock):**
  - `http1` (`definition`): `assert (Bytes.length buf >= off + len)` on entry; `assert (consumed <= len)` on return.
  - `io` (`call site`): `assert (consumed >= 0 && consumed <= unread_bytes)` immediately after `Ax_http1.Request_parser.feed`.
- **`router` ↔ `core` (Param Extraction Airlock):**
  - `router` (`definition`): Assert returned `Params.t` keys match the compiled `path_pattern` parameter count.
  - `core` (`call site`): Assert matched handler receives a `Context.t` whose route params are non-empty whenever the matched route declares parameters.
- **`core` ↔ `http1` (Response Serialization Airlock):**
  - `core` (`definition`): Assert status code is valid (`100..599`) and `Content-Length` (if set) matches fixed body byte length.
  - `http1` (`call site`): Assert serialized header block ends with `\r\n\r\n` before handing bytes to `io`.
