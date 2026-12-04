type config =
  { prefix : string
  ; root : string
  ; index : string option
  ; cache_control : string option
  ; max_file_bytes : int
  }

(** Defaults: [index = Some "index.html"],
    [cache_control = Some "public, max-age=3600"],
    [max_file_bytes = 16 MiB]. *)
val default_config : prefix:string -> root:string -> config

(** Serves [GET] and [HEAD] requests matching [prefix] from [root].

    - Only [GET] and [HEAD] are served; other methods under [prefix]
      return [405 Method Not Allowed] with [Allow: GET, HEAD]. Non-matching
      prefixes pass through to the next handler.
    - The URL path is percent-decoded (malformed [%XX] escapes return
      [400 Bad Request]); NUL bytes, backslashes, and ["."] / [".."]
      segments are rejected with [403 Forbidden] before any filesystem
      access, and [Unix.realpath] of the target must stay inside
      [Unix.realpath root] so symlinks cannot escape.
    - Directory paths resolve to [index] (default ["index.html"]).
    - Files larger than [max_file_bytes] return
      [413 Payload Too Large].
    - Responses carry [Content-Type] (built-in MIME table), a weak
      [W/"..."] [ETag] derived from (size, mtime), and
      [Accept-Ranges: bytes]. [If-None-Match] yields
      [304 Not Modified]. [HEAD] always returns headers only (never a
      partial entity). For [GET], a single [Range: bytes=start-end]
      yields [206 Partial Content] or [416 Range Not Satisfiable];
      [If-Range] disables range processing when its validator does not
      strongly match the current entity (weak validators never match per
      RFC 9110 §13.1.5). *)
val layer : config -> Ax_core.Middleware.t

(** Convenience shorthand for [layer (default_config ~prefix ~root)]. *)
val serve : prefix:string -> root:string -> Ax_core.Middleware.t

(** Terminal-handler variant of [serve]: requests whose path does not match
    [prefix] (default [""] — every path) get [404 Not Found] instead of
    passing through, so the result can be mounted directly as a route
    handler. [index] defaults to [Some "index.html"], [cache_control] to
    [Some "public, max-age=3600"], and [max_file_bytes] to 16 MiB.

    @raise Invalid_argument if [root] does not exist, is not a directory,
      [prefix] does not start with [\/], or [max_file_bytes < 0]. *)
val dir
  :  ?prefix:string
  -> ?index:string option
  -> ?cache_control:string
  -> ?max_file_bytes:int
  -> string
  -> Ax_core.Handler.t
