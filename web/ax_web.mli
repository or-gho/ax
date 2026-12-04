@@ portable

(** Pure, WASM-safe facade over the socket-free `ax` boxes.

    Re-exports every module that compiles without `unix`, sockets, or
    the `io`/`ws` runtime: requests, responses, routing, extraction, and
    SSE. Server, Io, Ws, middleware, and Test helpers stay in the `ax`
    facade — link [ax.web] (or [ax.web] + your own transport) for
    `wasm_of_ocaml` / `js_of_ocaml` targets. *)

(** Request line, target, method, version, headers, and body types plus
    smart constructors ([Request.get], [Request.post], ...). *)
module Request = Ax_types.Request

(** Response record, status/headers/body accessors, and smart
    constructors ([Response.text], [Response.html], [Response.json],
    [Response.sse], [Response.stream]). *)
module Response = Ax_types.Response

(** HTTP status codes and reason phrases. *)
module Status = Ax_types.Status

(** Case-insensitive header multimap. *)
module Headers = Ax_types.Headers

(** Cookie parsing/building helpers. *)
module Cookie = Ax_types.Cookie

(** Request/response body: fixed strings, streams, and chunked pulls. *)
module Body = Ax_types.Body

(** HTTP method enumeration. *)
module Method = Ax_types.Method

(** HTTP version enumeration. *)
module Version = Ax_types.Version

(** Server-Sent Events: typed [event] values, [format], and the
    incremental WHATWG [Parser]. *)
module Sse = Ax_types.Sse

(** Framework error type shared across boxes. *)
module Error = Ax_types.Error

(** Route path parameters ([/users/:id] captures). *)
module Params = Ax_router.Params

(** Route table, radix tree, and path-pattern matching. *)
module Router = Ax_router

(** Application record, route registration, middleware pipeline, and
    [App.handle] request dispatch. *)
module App = Ax_core.App

(** Per-request context: request, params, and typed key/value store. *)
module Context = Ax_core.Context

(** Handler type and middleware signature. *)
module Handler = Ax_core.Handler

module Middleware = Ax_core.Middleware

(** Applicative extractors: [Params], [Query], [Headers], [Cookies],
    [Body], [Json], [Form], [Multipart], and [Combinators]. *)
module Extract = Ax_extract
