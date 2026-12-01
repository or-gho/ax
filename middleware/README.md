# `middleware/` Box

**Purpose:** Optional independent wrappers that transform handlers to add functionality like CORS, logging, auth.

**Owns:**
- Concrete middleware wrappers: `cors`, `logger`, `auth`, `recover`,
  `request_id`, `security_headers`, `static`
- Per-middleware configuration records
- Documentation of each wrapper's pre-handler and post-handler behavior

**Does not do:**
- Middleware composition or ordering (`core/middleware/` owns `Ax_middleware.t` and `chain`)
- Depending on other middleware implementations
- Depending on `io/` or `http1/`
- Routing decisions
- Business logic execution

**Inputs:** `Ax_core.Handler.t`

**Outputs:** Wrapped `Ax_core.Handler.t`

**Depends on:**
- `core/` (for `Handler.t`, `Ax_middleware.t`, and `Context.t`)
- `types/` (for `Request`, `Response`, `Headers`, `Method`, and `Status`)

**Depended on by:**
- `lib/` (public `ax` facade re-export)
- User applications through the public `Middleware` API

**Invariants:**
- Middleware must preserve handler signature (`Context.t -> Response.t`)
- Middleware must be composable in any order through `Ax_core.Middleware.chain`
- Middleware must not break handler execution
- Middleware must not depend on another middleware library

**Children:**
- `cors/` - CORS middleware
- `logger/` - Request logging middleware
- `auth/` - Authentication middleware
- `recover/` - unhandled-exception guard (500 safety net)
- `request_id/` - `X-Request-Id` correlation
- `security_headers/` - safe default security headers
- `static/` - hardened directory file server

```ocaml
open Ax_types

let headers l =
  match Headers.of_list l with Ok h -> h | Error e -> failwith e

let params l =
  match Ax_router.Params.of_list l with Ok p -> p | Error e -> failwith e

let () =
  let big_body = String.make 1500 'a' in
  let req =
    Request.make
      Method.Get
      (Request.Target.make "/hello")
      Version.Http11
      (headers [ ("origin", "https://example.com") ])
      (Body.of_string big_body)
  in
  let ctx = Ax_core.Context.create req (params []) in
  let handler _ctx =
    Response.make
      Status.ok
      (headers [ ("content-type", "text/plain") ])
      (Body.of_string big_body)
  in
  let corsed =
    Ax_middleware.Cors.make
      ~config:{ Ax_middleware.Cors.default with
                allowed_origins = [ "https://example.com" ] }
      ()
  in
  let logged = Ax_middleware.Logger.make ~sink:(fun _ -> ()) () in
  let app = Ax_core.Middleware.chain [ corsed; logged ] handler in
  let resp = app ctx in
  let opt = function Some s -> s | None -> "<none>" in
  Printf.printf "status=%d cors=%s\n"
    (Status.code (Response.status resp))
    (opt (Headers.get (Response.headers resp) "access-control-allow-origin"))
```

Production batteries compose the same way — `Recover` outermost so it sees
handler exceptions, `Request_id` early for correlation, `Security_headers` and
`Static` decorating responses:

```ocaml
open Ax_types

let () =
  let handler _ctx = Response.text "ok" in
  let app =
    Ax_core.Middleware.chain
      [
        Ax_middleware.Recover.default;
        Ax_middleware.Request_id.default;
        Ax_middleware.Security_headers.default;
        Ax_middleware.Static.serve ~prefix:"/assets" ~root:"/nonexistent-ax-public";
      ]
      handler
  in
  let req =
    Request.get "/assets/app.js"
      ~headers:(Headers.of_list_exn [ ("x-request-id", "req-42") ])
  in
  let ctx = Ax_core.Context.create req Ax_router.Params.empty in
  let resp = app ctx in
  Printf.printf "status=%d rid=%s nosniff=%s\n"
    (Status.code (Response.status resp))
    (match Headers.get (Response.headers resp) "x-request-id" with
     | Some s -> s
     | None -> "<none>")
    (match Headers.get (Response.headers resp) "x-content-type-options" with
     | Some s -> s
     | None -> "<none>")
```

**Decisions:**
- Each child is an independent `handler -> handler` wrapper; shared composition lives in `core/middleware/`.
- Middleware may read and update `Ax_core.Context.t` typed state, but may not construct routing decisions or socket state.
- Error responses are represented as `Types.Response.t` values; middleware does not define a separate error channel.

**Open questions:**
- Concrete config defaults and edge-case behavior are deferred to each child spec.
