(** RFC 9110 conditional caching for safe methods. Runs only on [GET] and
    [HEAD] requests whose response status is 2xx and whose body is fixed
    ([Body.String]/[Body.empty]); streaming bodies ([Body.stream],
    [Body.seq]) and all other methods pass through untouched.

    When the handler did not set [ETag], a deterministic 64-bit FNV-1a
    digest of the body bytes is emitted as a quoted entity-tag; with
    [~weak:true] it is emitted as a weak tag ([W/"..."]). A handler-set
    [ETag] is always preserved and still evaluated against
    [If-None-Match].

    [If-None-Match] is parsed per RFC 9110 §13.1.2: [*], single tags, and
    comma-separated lists, using weak comparison (optional [W/] prefixes
    are stripped). On match the response becomes [304 Not Modified] with
    [Body.empty], preserving [ETag], [Cache-Control], [Vary], [Expires],
    and [Last-Modified]. *)
val layer : ?weak:bool -> unit -> Ax_core.Middleware.t

(** [layer ()] — strong tags. *)
val default : Ax_core.Middleware.t
