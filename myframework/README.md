# `myframework` (Top Level)

**Purpose:** The public API and entry point that wires all components together.

**Owns:**
- Public user-facing API re-exports
- Server startup and configuration validation
- Framework initialization
- Wiring `io/` to `core/` without adding framework logic

**Does not do:**
- Any business logic of its own
- Direct implementation of parsing, routing, extraction, middleware, or socket management
- Exposing internal implementation details

**Inputs:** User configuration and handlers

**Outputs:** Running server instance or a startup/configuration error

**Depends on:**
- `io/` (for listener/server lifecycle)
- `core/` (for request handling)
- `router/` (for the router interface)
- `middleware/` (for public middleware wrappers)
- `extract/` (for public extractor API)
- `types/` (for public boundary types)

**Depended on by:** User's application code

**Invariants:**
- Must provide a clean, stable public API
- Must handle configuration errors gracefully before binding a socket
- Must not expose internal implementation details
- Must not duplicate logic owned by `io/`, `core/`, `router/`, `middleware/`, or `extract/`

**Children:**
- `config/` - Configuration parsing and validation
- `server/` - Server lifecycle management
- `api/` - Public API surface

```ocaml
open Ax

let () =
  let app = App.create () in
  let app =
    App.use app (Logger.make ~sink:(fun _ -> ()) ())
    |> fun a -> App.use a (Cors.make ())
  in
  let app =
    App.get app "/hello/:name" (fun ctx ->
        let name =
          match Extract.Params.string "name" ctx with
          | Ok s -> s
          | Error _ -> "anon"
        in
        Response.make Status.ok Headers.empty
          (Body.of_bytes ("hello " ^ name)))
  in
  let req =
    Request.make Method.Get
      (Request.Target.make ~path:"/hello/world" ~query:"")
      Version.Http11 Headers.empty Body.empty
  in
  let resp = App.handle app req in
  assert (Status.code (Response.status resp) = 200)
```

**Decisions:**
- Minimal public API surface: re-export `App`, `Context`, `Request`, `Response`, `Headers`, `Method`, `Status`, `Extract`, `Middleware`, and `Router` so a user app only needs `open Myframework` (or `open Ax`) to define routes, extractors, and middleware.
- Configuration is a typed `Config.t` record with sensible defaults (`host`, `port`, `max_header_bytes`, `max_body_bytes`, `read_timeout_ms`, `write_timeout_ms`, and optional TLS config) validated at startup before binding a socket.
- No plugin registry: the first-class router module, `handler -> handler` middleware, and typed `Context` key-value store already provide extensibility without dynamic runtime overhead.
- `myframework/` is glue only: it validates config, builds the app/router/middleware stack supplied by the user, and calls the `io/` server entry point.

**Open questions:**
- Graceful shutdown hook shape is deferred to `server/` and `io/` contracts.
