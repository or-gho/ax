(** Stateful in-memory test client maintaining a cookie jar across requests. *)
type client

(** Creates a stateful test client with an empty cookie jar. *)
val client : Ax_core.App.t -> client

(** Returns current active [(name, value)] entries in the client's cookie jar. *)
val cookies : client -> (string * string) list

(** Empties the client's cookie jar. *)
val clear_cookies : client -> unit

(** Stateless one-shot request helper (no cookie jar). Splits [target] on the
    first ['?'] into [(path, ?query)] before constructing [Request.Target]. *)
val request
  :  ?headers:(string * string) list
  -> ?body:Ax_types.Body.t
  -> Ax_core.App.t
  -> Ax_types.Method.t
  -> string
  -> Ax_types.Response.t

(** Stateful request through [client]: injects stored cookies into the outgoing
    [Cookie] header (merging with any explicit [Cookie] in [headers]) and
    updates the jar from every [Set-Cookie] header in the response (handling
    [Max-Age=0] / expired cookies by deleting the entry). *)
val send
  :  ?headers:(string * string) list
  -> ?body:Ax_types.Body.t
  -> client
  -> Ax_types.Method.t
  -> string
  -> Ax_types.Response.t

val get : ?headers:(string * string) list -> client -> string -> Ax_types.Response.t
val delete : ?headers:(string * string) list -> client -> string -> Ax_types.Response.t

val post_json
  :  ?headers:(string * string) list
  -> client
  -> string
  -> string
  -> Ax_types.Response.t

val post_form
  :  ?headers:(string * string) list
  -> client
  -> string
  -> (string * string) list
  -> Ax_types.Response.t

val put_json
  :  ?headers:(string * string) list
  -> client
  -> string
  -> string
  -> Ax_types.Response.t

(** In-memory WebSocket client connected to an [App.t] upgrade route.
    Performs the RFC 6455 handshake via [App.handle] and bridges the
    upgrade transport over a Unix socketpair; the server handler runs on
    a dedicated thread. No sockets beyond the local socketpair are used. *)
type ws_client

(** Connects to [path] (default ["/ws"]) on [app], expecting a
    [101 Switching Protocols] response. Raises [Failure] if the route
    does not upgrade. *)
val ws_connect : ?path:string -> Ax_core.App.t -> ws_client

(** Sends a masked client Text frame. *)
val ws_send_text : ws_client -> string -> unit

(** Sends a masked client Ping frame with optional payload. *)
val ws_ping : ?payload:string -> ws_client -> unit -> unit

(** Sends a masked Close frame and half-closes the client side. *)
val ws_close : ws_client -> unit

(** Blocks until the next decoded server event; [None] once the peer
    closed or the transport reached EOF. *)
val ws_recv : ws_client -> Ax_ws.Types.event option
