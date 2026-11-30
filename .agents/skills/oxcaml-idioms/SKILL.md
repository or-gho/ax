---
name: oxcaml-idioms
description: Idiomatic OxCaml syntax, unboxed layouts, local/exclave modes, and [@zero_alloc] verification rules for ax-oxcaml.
---

# Idiomatic OxCaml: Concrete Syntax, Modes & Layouts

Use these verified OxCaml idioms (from `avsm/httpz`, `bytesrw`, and `oxcaml.org`) so hot-path code achieves true zero heap allocation while keeping public `.mli` files clean and readable.

## 1. Exact OxCaml Syntax Reference

### A. Unboxed Records (`#{...}`) & Projection (`.#`)
Unboxed records live in registers/stack slots with zero heap header. Define, construct, match, and project with `#`:

```ocaml
type span = #{ off : int16#; len : int16# }

let make_span ~off ~len : span = #{ off; len }
let span_len (sp : span) : int16# = sp.#len
let unpack #{ off; len } = #(off, len)  (* unboxed tuple #(...) *)
```

*Note: Unboxed record field names live in a separate namespace from normal boxed records.*

### B. Unboxed Primitives (`int16#`, `int64#`, `char#`) & `[@zero_alloc]`
Use unboxed primitives (`#16s`, `#64L`, `#'\r'`) and annotate hot-path helpers with `[@inline] [@zero_alloc]` so the compiler statically rejects any accidental heap boxing:

```ocaml
let[@inline] [@zero_alloc] is_crlf (buf : bytes @ local) ~(pos : int) : bool =
  Bytes.unsafe_get buf pos = '\r' && Bytes.unsafe_get buf (pos + 1) = '\n'
```

### C. Local Mode (`@ local`), `stack_`, and `exclave_`
- **`(x : t @ local)`** (or `local_ x`): Parameter borrowed by callee; compiler guarantees it never escapes to a ref, global, or heap closure.
- **`stack_ expr`**: Forces a record/tuple/cons cell onto the call stack instead of the GC heap.
- **`exclave_ expr`**: Required when a function returns a `@ local` value into its caller's stack region (e.g., building a stack-allocated header list):

```ocaml
type header_span = #{ name : span; value : span }

val find_header :
  bytes @ local -> header_span list @ local -> string -> span option @ local

let rec find_header (buf @ local) (headers @ local) target =
  exclave_
  match headers with
  | [] -> None
  | #{ name; value } :: rest ->
    if span_equal_ci buf name target then Some value
    else find_header buf rest target
```

- **Mutable loops over recursive heap closures:** Inside `[@zero_alloc]` functions, prefer `while` loops with `mutable` local bindings (note: mutable record fields and `ref` contents cannot hold `@ local` values).

## 2. Boundary & Readability Rules

1. **Hide Unboxed Layouts Behind Abstract `.mli` Types (`BLOCKER`):** Keep `span`, `int16#`, `char#`, and `#{...}` inside `.ml` files and private internal modules. Public `.mli` files (`Ax.Types`, `Ax.Core`, `Ax.Extract`, `Ax.Middleware`) must expose clean standard OCaml types (`int`, `string`, `bytes`, abstract `t`).
2. **Annotate `@ local` Only at Proven Hot-Path Seams (`SIMPLIFY`):**
   - Use `@ local` on transient request/header buffers, scratch slices, and parser state inside `http1/` and `io/` loops.
   - Never annotate every helper with `@ local` just because it compiles; if a value is short-lived and already scalar-replaced or doesn't escape, keep the signature simple.
   - Avoid mode clutter on cold setup paths: do **not** add `@ local` or `exclave_` to route registration (`App.get`), config validation, or startup wiring.
3. **Domain Safety via Modes (`portable` / `contended`):**
   - Mark `Router.S` instances and `Core.App.t` handlers safe for multi-domain worker pools (`SO_REUSEPORT` domains) by avoiding shared mutable state—prefer OxCaml `portable` annotations on read-only route tables rather than locks.

## 3. Zero-Allocation Verification Rules (No Guessing!)

- **Enforce `[@zero_alloc]` on Hot-Path Parsers/Serializers (`BLOCKER`):** Annotate core scanning/comparison/serialization helpers in `http1/` with `[@zero_alloc]` (or `[@zero_alloc opt]`) AND assert `minor_words = 0` in `test/test_http1.ml` `ppx_expect` tests.
- **Never Assume Zero-Alloc—Measure `minor_words` (`BLOCKER`):**
  - Every zero-allocation hot path (`Http1.Request_parser`, `Http1.Header_parser`, `Http1.Response_serializer.serialize_into`, `Io.Buffers`) **must** have a `ppx_expect` allocation test asserting exact `Gc.allocated_bytes` / `minor_words` delta (`0 words` after warmup).
  - If an OxCaml change compiles with `@ local` or `#{...}` but `minor_words` in `bench/` does not drop, find where a closure, `option`, or `result` is still boxing on the heap (`#{ tag; payload }` unboxed tuples/records eliminate `Some x` / `Ok x` boxing).
- **Buffer Lifetime Airlocks (`local_` + Paired Bounds):**
  - When a span points into a `@ local` `bytes` buffer, assert `0 <= off`, `0 <= len`, `off + len <= Bytes.length buf` at entry, and ensure lazy `string` materialization (`Bytes.sub_string`) only runs when a caller explicitly requests an escaping `string`.
