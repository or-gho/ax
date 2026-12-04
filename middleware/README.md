# `middleware/` Box

**Purpose:** Optional independent wrappers that transform handlers to add functionality like CORS, logging, auth.

**Owns:**
- Concrete middleware wrappers: `cors`, `logger`, `auth`, `recover`,
  `request_id`, `security_headers`, `rate_limit`, `etag`, `body_limit`,
  `timeout`, `static`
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
- `rate_limit/` - domain-safe token-bucket rate limiter (429 + Retry-After)
- `etag/` - RFC 9110 conditional caching (ETag + 304 Not Modified)
- `body_limit/` - early request-body size guard (413 Payload Too Large)
- `timeout/` - cooperative deadline guard (504 Gateway Timeout)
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

`Rate_limit` keeps a per-key token bucket inside the middleware instance
(`Atomic.t` CAS state — safe across domains, no module-level mutable
state). `Etag` emits a deterministic FNV-1a digest on fixed-body `GET`/`HEAD`
responses and answers matching `If-None-Match` requests with `304`:

```ocaml
open Ax_types

let () =
  let now = ref 0L in
  let limiter =
    Ax_middleware.Rate_limit.layer
      ~config:{ Ax_middleware.Rate_limit.default_config with
                capacity = 2
              ; refill_per_sec = 1
              ; now_ms = (fun () -> !now) }
      ()
  in
  let app =
    Ax_core.Middleware.chain [ limiter; Ax_middleware.Etag.default ]
      (fun _ -> Response.text "hello")
  in
  let call ?headers () =
    let req = Request.get ?headers "/" in
    let ctx = Ax_core.Context.create req Ax_router.Params.empty in
    app ctx
  in
  let show tag resp =
    Printf.printf "%s status=%d etag=%s remaining=%s\n" tag
      (Status.code (Response.status resp))
      (match Headers.get (Response.headers resp) "etag" with
       | Some s -> s
       | None -> "-")
      (match Headers.get (Response.headers resp) "x-ratelimit-remaining" with
       | Some s -> s
       | None -> "-")
  in
  let resp1 = call () in
  let et =
    match Headers.get (Response.headers resp1) "etag" with
    | Some s -> s
    | None -> failwith "missing etag"
  in
  show "req1" resp1;
  show "req2-if-none-match" (call ~headers:(Headers.of_list_exn [ "if-none-match", et ]) ());
  show "req3" (call ())
```

Expected output:

```text
req1 status=200 etag="a430d84680aabd0b" remaining=1
req2-if-none-match status=304 etag="a430d84680aabd0b" remaining=0
req3 status=429 etag=- remaining=0
```

`Body_limit` rejects oversized declared `Content-Length` or materialized
bodies before the handler runs; `Timeout` attaches an absolute deadline to
the context (`deadline_ms`/`remaining_ms`/`check`) and converts expiry into
`504`:

```ocaml
open Ax_types

let () =
  let now = ref 1000L in
  let app =
    Ax_core.Middleware.chain
      [
        Ax_middleware.Timeout.make ~now_ms:(fun () -> !now) 50;
        Ax_middleware.Body_limit.make 4;
      ]
      (fun ctx ->
         Ax_middleware.Timeout.check ~now_ms:(fun () -> !now) ctx;
         Response.text "ok")
  in
  let call ?body () =
    let req =
      Request.make Method.Post (Request.Target.make "/") Version.Http11
        Headers.empty
        (match body with
         | Some b -> Body.of_string b
         | None -> Body.empty)
    in
    let ctx = Ax_core.Context.create req Ax_router.Params.empty in
    app ctx
  in
  let show tag resp =
    Printf.printf "%s status=%d\n" tag (Status.code (Response.status resp))
  in
  show "small" (call ~body:"1234" ());
  show "big" (call ~body:"12345" ());
  now := 1200L;
  show "late" (call ~body:"1" ())
```

Expected output:

```text
small status=200
big status=413
late status=504
```

`Logger.structured` emits a typed `entry` per request for custom telemetry
backends; `Logger.format_entry` renders it as a single-line logfmt string
with log-injection escaping:

```ocaml
open Ax_types

let headers l =
  match Headers.of_list l with Ok h -> h | Error e -> failwith e

let params l =
  match Ax_router.Params.of_list l with Ok p -> p | Error e -> failwith e

let () =
  let entries = ref [] in
  let logged =
    Ax_middleware.Logger.structured ~on_entry:(fun e -> entries := e :: !entries)
  in
  let app = Ax_core.Middleware.chain [ logged ] (fun _ -> Response.text "hi") in
  let req =
    Request.make Method.Get (Request.Target.make "/users/42") Version.Http11
      (headers [ ("x-request-id", "req-1") ])
      Body.empty
  in
  let ctx = Ax_core.Context.create req (params []) in
  ignore (app ctx);
  (match List.hd !entries with
   | e ->
     Printf.printf "status=%d bytes=%s dur_ok=%b\n"
       e.Ax_middleware.Logger.status
       (match e.Ax_middleware.Logger.response_bytes with
        | Some n -> string_of_int n
        | None -> "-")
       (e.Ax_middleware.Logger.duration_us >= 0);
     Printf.printf "%s\n"
       (Ax_middleware.Logger.format_entry
          { Ax_middleware.Logger.method_ = Method.Get
          ; path = "/users/42\r\nforged: yes"
          ; status = 200
          ; duration_us = 184
          ; request_id = Some "req-1"
          ; response_bytes = Some 2
          })
   | exception _ -> print_endline "no-entry")
```

Expected output:

```text
status=200 bytes=2 dur_ok=true
method=GET path="/users/42\r\nforged: yes" status=200 duration_us=184 request_id=req-1 bytes=2
```

**Decisions:**
- Each child is an independent `handler -> handler` wrapper; shared composition lives in `core/middleware/`.
- Middleware may read and update `Ax_core.Context.t` typed state, but may not construct routing decisions or socket state.
- Error responses are represented as `Types.Response.t` values; middleware does not define a separate error channel.

**Open questions:**
- Concrete config defaults and edge-case behavior are deferred to each child spec.
