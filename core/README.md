# `core/` Box

## Purpose
Turns a `Request` into a `Response` by running middleware, routing, and the user's handler.

## Owns
Handler and context types, middleware type and composition, the app (route registration), dispatch, and converting failures into responses.

## Does not do
Sockets, byte parsing, wire formats, or knowing which router implementation is used.

## Inputs and outputs
`Request` (from `types/`) → `Response` (from `types/`). Registers routes against the router interface.

## Depends on / Depended on by
Depends on: `types/` and `router/` interface only. Depended on by: `io/`, `middleware/`, `extract/`, `lib/` (`ax`).

## Invariants
- Every request produces exactly one response, even when a handler fails.
- Middleware runs in registration order on the way in and reverse order on the way out.
- A handler never sees a request that no route matched; not-found is handled before it.

## Children
- `handler/` - Handler shape and user-code invocation.
- `context/` - Per-request context and state.
- `middleware/` - Middleware type and composition.
- `app/` - Application construction and route registration.
- `dispatch/` - Route lookup and request-to-handler flow.
- `error_handling/` - Conversion of failures into responses.

## Decisions
- Use direct style for handlers; OCaml 5 effects can support suspension below core while keeping core independent of the event loop.
- Use a typed key-value store for per-request state so middleware can pass values without core knowing their types.
- Hold the route table as a persistent `Ax_router.Radix.t` snapshot inside an immutable `App.t`, so worker domains share it without locks (`~router` remains accepted for compatibility).
- Group routes with `App.scope`/`App.merge` (sub-app middleware stays inside the outer pipeline) and customize misses with `App.not_found`; `HEAD` requests fall back to `GET` responders with the body stripped.
- Use `handler -> handler` middleware so middleware composes with function composition.
- Choose context-based handlers: a single per-request value can expose request data, route params, and typed middleware state, keeping JSON handlers from needing separate arguments or state lookups. The child specs did not yet contain concrete side-by-side examples; this decision follows their documented responsibilities.

## Open questions
- Which context values can be `local` in OxCaml modes? Defer to child specs where concrete types are designed.

## Example

```ocaml
open Ax_core
open Ax_types

let () =
  let app = App.create () in
  let user_key = Context.create_key "user" in

  (* Onion middleware: prints on the way in. *)
  let tracer name (next : Handler.t) : Handler.t =
    fun ctx -> Printf.printf "enter %s\n%!" name; next ctx
  in
  let app = App.use (tracer "auth") app in
  let app = App.use (tracer "log") app in
  let app =
    App.get "/hello/:name"
      (fun ctx ->
        let name = match Context.param ctx "name" with Some n -> n | None -> "?" in
        let ctx = Context.set ctx user_key name in
        let user = match Context.get ctx user_key with Some u -> u | None -> "?" in
        Response.make Status.ok Headers.empty
          (Body.of_string (Printf.sprintf "hello %s (%s)" name user)))
      app
  in

  let req = Request.get "/hello/bob" in
  let resp = App.handle app req in
  assert (Status.code (Response.status resp) = 200);

  let missing =
    Request.make Method.Get
      (Request.Target.make "/nope")
      Version.Http11 Headers.empty Body.empty
  in
  let resp404 = App.handle app missing in
  assert (Status.code (Response.status resp404) = 404)
```
