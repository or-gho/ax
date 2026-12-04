
@@ portable

type t

(** Raw bidirectional byte transport handed to an upgrade handler after
    the [101 Switching Protocols] response has been fully flushed.

    [read buf off len] blocks until at least one byte is available and
    returns the count copied into [buf[off..off+n)]; it returns [0] on
    EOF and [-1] when the transport requests a graceful shutdown (the
    handler should run its close handshake and return). [write s]
    transmits [s] in full and may raise on a dead connection. [close]
    releases the underlying descriptor; it is called exactly once by the
    upgrade runner after the handler returns or raises. *)
type upgrade_transport =
  { read : bytes -> int -> int -> int
  ; write : string -> unit
  ; close : unit -> unit
  }

(** [version] defaults to [Version.Http11]. *)
val make : ?version:Version.t -> Status.t -> Headers.t -> Body.t -> t

val version : t -> Version.t
val status : t -> Status.t

(** [status_code t = Status.code (status t)]. *)
val status_code : t -> int

val headers : t -> Headers.t
val body : t -> Body.t

(** [text ~status ~headers body] builds a [text/plain; charset=utf-8]
    response. [status] defaults to [Status.ok]; [Content-Type] is only set
    when absent from [headers]. *)
val text : ?status:Status.t -> ?headers:Headers.t -> string -> t

(** Like [text] with [text/html; charset=utf-8]. *)
val html : ?status:Status.t -> ?headers:Headers.t -> string -> t

(** Like [html] but prepends ["<!DOCTYPE html>\n"] when the body does not
    already start with a doctype declaration (case-insensitive
    [<!DOCTYPE html>] / [<!doctype html>]). *)
val html_document : ?status:Status.t -> ?headers:Headers.t -> string -> t

(** Like [text] with [application/json; charset=utf-8]. *)
val json : ?status:Status.t -> ?headers:Headers.t -> string -> t

(** Builds a streaming response backed by [Body.of_stream]. Sets
    [content-type] (default ["application/octet-stream"]) if not already
    present in [headers]. *)
val stream
  :  ?status:Status.t
  -> ?headers:Headers.t
  -> ?content_type:string
  -> (unit -> string option)
  -> t

(** Builds a Server-Sent Events streaming response ([Status.ok] default) with
    [content-type: text/event-stream; charset=utf-8],
    [cache-control: no-cache], and [x-accel-buffering: no] (unless overridden
    in [headers]), formatting each [Sse.event] via [Sse.format]. *)
val sse : ?status:Status.t -> ?headers:Headers.t -> Sse.event Seq.t -> t

(** [redirect ?status location] builds an empty-body redirect with a
    [Location] header. [status] defaults to [Status.found] and must be in
    [300..399]; [location] must be non-empty. Invalid header characters raise
    [Invalid_argument]. *)
val redirect : ?status:Status.t -> string -> t

(** Returns a copy of the response with [name: value] added. Raises
    [Invalid_argument] when the header name or value fails validation. *)
val with_header : string -> string -> t -> t

(** Returns a copy of the response with a new status code. *)
val with_status : Status.t -> t -> t

(** Appends a [Set-Cookie] header to [t] without overwriting previously added
    cookies (header multimaps keep every [set-cookie] line). *)
val with_cookie : Cookie.t -> t -> t

(** Convenience for [with_cookie (Cookie.clearing ?path ?domain name) t]. *)
val clear_cookie : ?path:string -> ?domain:string -> string -> t -> t

(** Attaches a protocol-upgrade handler (e.g. WebSocket) to the response.
    Wire-agnostic: [core] and [http1`] serialize the response normally;
    the transport layer ([io`]) invokes the handler with an
    [upgrade_transport] once the response bytes are flushed, then owns
    the connection outside the HTTP/1.1 state machine. *)
val with_upgrade : (upgrade_transport -> unit) -> t -> t

(** [Some fn] when the response carries an upgrade handler. *)
val upgrade_handler : t -> (upgrade_transport -> unit) option

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
