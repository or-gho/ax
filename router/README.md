# `router/` Box

**Purpose:** Maps a method and path to a stored value and path parameters, reporting match, no-match, or method-not-allowed.

**Owns:**
- Route matching (method + path → stored value)
- Path parameter extraction
- Route table management
- Not-found handling

**Does not do:**
- Running handlers
- Modifying request/response headers or bodies
- Business logic execution
- I/O operations

**Inputs:** `Method` and path from a request target

**Outputs:** Router result: matched stored value and params, no matching path, or a matching path with unsupported method; it does not know that the stored value may be a handler or construct a response.

**Depends on:**
- `types/` (for `Method` and request target data)
- `router.mli` (generic router contract; stdlib otherwise)

**Depended on by:** `core/` (dispatch uses router)

**Invariants:**
- Route matching must be deterministic
- Path parameters must be correctly extracted
- Not-found must be handled consistently
- No route collisions allowed

**Children:**
- `interface/` - Router interface and result contract
- `path_pattern/` - Route path pattern representation and matching rules
- `simple/` - Initial router implementation
- `radix/` - Compressed trie router implementation
- `params/` - Path parameter extraction

**Decisions:**
- The router interface is generic in its stored value (`'h`); it never depends on or names the handler type. `core/` instantiates it with its handler type.
- The router returns one of `Match(value, params)`, `No_match`, or `Method_not_allowed(allowed_methods)`; core owns mapping the result to a response. This distinguishes an unknown path from a known path with an unsupported method.
- Path parameter bindings (`name -> string`) are owned by `router/interface/`; `extract/` can build typed views over them.
- Rejected: moving the handler into `types/`, because `types/` holds data only and handler shape awaits the style decision.
- Rejected: returning opaque route IDs for a core-side handler table, because that adds indirection without benefit over a generic interface.

**Open questions:**
- Should we support nested routes?
- What path-pattern syntax and precedence rules should apply, including trailing-slash behavior?
- What data structure should the initial route table use, and what registration collision policy applies?
- How are allowed methods represented and ordered in `Method_not_allowed` results?
- How are duplicate parameter names handled, and is parameter lookup ordered?
- How to handle route parameter validation?

## Example

```ocaml
open Ax_router
open Ax_types

let () =
  let router = Simple.create () in
  let register method_ pattern value =
    match Simple.add router method_ pattern value with
    | Ok _ -> ()
    | Error e -> failwith e
  in
  register Method.Get "/users/new" 1;
  register Method.Get "/users/:id" 2;
  register Method.Post "/users/:id" 3;
  register Method.Get "/files/*" 4;
  (match Simple.lookup router Method.Get "/users/42" with
   | Simple.Match (2, params) ->
     assert (Params.get params "id" = Some "42")
   | _ -> failwith "expected /users/:id match");
  (match Simple.lookup router Method.Delete "/users/42" with
   | Simple.Method_not_allowed [Method.Get; Method.Post] -> ()
   | _ -> failwith "expected 405-style method_not_allowed");
  (match Simple.lookup router Method.Get "/files/a/b/c" with
   | Simple.Match (4, _) -> ()
   | _ -> failwith "expected wildcard match");
  assert (Simple.lookup router Method.Get "/missing" = Simple.No_match)
```

`Ax_router.Radix` is a drop-in alternative to `Ax_router.Simple`: a segment trie
that shares `Path_pattern.compile` for grammar and validation, and is
verified outcome-identical to `Simple` by a `QCheck` oracle. `add` is
persistent: it returns an updated immutable trie, so a snapshot can be
shared across worker domains without locks.

```ocaml
open Ax_router
open Ax_types

let () =
  let register router method_ pattern value =
    match Radix.add router method_ pattern value with
    | Ok router -> router
    | Error e -> failwith e
  in
  let router = register (Radix.create ()) Method.Get "/users/new" 1 in
  let router = register router Method.Get "/users/:id" 2 in
  let router = register router Method.Post "/users/:id" 3 in
  let router = register router Method.Get "/files/*" 4 in
  (match Radix.lookup router Method.Get "/users/42" with
   | Radix.Match (2, params) ->
     assert (Params.get params "id" = Some "42")
   | _ -> failwith "expected /users/:id match");
  (match Radix.lookup router Method.Delete "/users/42" with
   | Radix.Method_not_allowed [Method.Get; Method.Post] -> ()
   | _ -> failwith "expected 405-style method_not_allowed");
  (match Radix.lookup router Method.Get "/files/a/b/c" with
   | Radix.Match (4, _) -> ()
   | _ -> failwith "expected wildcard match");
  assert (Radix.lookup router Method.Get "/missing" = Radix.No_match)
```
