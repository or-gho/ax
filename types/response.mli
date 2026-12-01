
@@ portable

type t

val make : ?version:Version.t -> Status.t -> Headers.t -> Body.t -> t
(** [version] defaults to [Version.Http11]. *)

val version : t -> Version.t
val status : t -> Status.t
val status_code : t -> int
(** [status_code t = Status.code (status t)]. *)
val headers : t -> Headers.t
val body : t -> Body.t

val text : ?status:Status.t -> ?headers:Headers.t -> string -> t
(** [text ~status ~headers body] builds a [text/plain; charset=utf-8]
    response. [status] defaults to [Status.ok]; [Content-Type] is only set
    when absent from [headers]. *)

val html : ?status:Status.t -> ?headers:Headers.t -> string -> t
(** Like [text] with [text/html; charset=utf-8]. *)

val json : ?status:Status.t -> ?headers:Headers.t -> string -> t
(** Like [text] with [application/json; charset=utf-8]. *)

val stream :
  ?status:Status.t ->
  ?headers:Headers.t ->
  ?content_type:string ->
  (unit -> string option) ->
  t
(** Builds a streaming response backed by [Body.of_stream]. Sets
    [content-type] (default ["application/octet-stream"]) if not already
    present in [headers]. *)

val sse :
  ?status:Status.t ->
  ?headers:Headers.t ->
  Sse.event Seq.t ->
  t
(** Builds a Server-Sent Events streaming response ([Status.ok] default) with
    [content-type: text/event-stream; charset=utf-8],
    [cache-control: no-cache], and [x-accel-buffering: no] (unless overridden
    in [headers]), formatting each [Sse.event] via [Sse.format]. *)

val redirect : ?status:Status.t -> string -> t
(** [redirect ?status location] builds an empty-body redirect with a
    [Location] header. [status] defaults to [Status.found] and must be in
    [300..399]; [location] must be non-empty. Invalid header characters raise
    [Invalid_argument]. *)

val with_header : string -> string -> t -> t
(** Returns a copy of the response with [name: value] added. Raises
    [Invalid_argument] when the header name or value fails validation. *)

val with_status : Status.t -> t -> t
(** Returns a copy of the response with a new status code. *)

val with_cookie : Cookie.t -> t -> t
(** Appends a [Set-Cookie] header to [t] without overwriting previously added
    cookies (header multimaps keep every [set-cookie] line). *)

val clear_cookie : ?path:string -> ?domain:string -> string -> t -> t
(** Convenience for [with_cookie (Cookie.clearing ?path ?domain name) t]. *)

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
