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
