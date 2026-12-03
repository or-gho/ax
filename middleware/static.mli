type config =
  { prefix : string
  ; root : string
  ; index : string option
  ; cache_control : string option
  }

(** Defaults: [index = Some "index.html"],
    [cache_control = Some "public, max-age=3600"]. *)
val default_config : prefix:string -> root:string -> config

(** Serves [GET] and [HEAD] requests matching [prefix] from [root] with strict
    path-traversal protection, built-in MIME detection (html, css, js, mjs,
    json, svg, png, jpg/jpeg, gif, webp, ico, woff2, txt, wasm, fallback
    [application/octet-stream]), weak [ETag] + [304 Not Modified] support on
    [If-None-Match], and [Body.empty] on [HEAD]. Non-matching prefixes pass
    through to the next handler; [POST]/[PUT]/[DELETE] under [prefix] return
    [405 Method Not Allowed] with [Allow: GET, HEAD]. *)
val layer : config -> Ax_core.Middleware.t

(** Convenience shorthand for [layer (default_config ~prefix ~root)]. *)
val serve : prefix:string -> root:string -> Ax_core.Middleware.t

(** Safe static file and directory handler with ETag and byte-range support.

    Serve files rooted at [root] directory.
    - Only responds to [GET] and [HEAD] requests (returns [405 Method Not
      Allowed] with [Allow: GET, HEAD] otherwise).
    - Percent-decodes the request path (rejecting malformed [%XX] with
      [400 Bad Request]), rejects NUL bytes, backslashes, or [..] segments
      with [403 Forbidden], and verifies [Unix.realpath] of the target stays
      inside [Unix.realpath root] (blocking symlink escapes).
    - Maps URL path relative to [prefix] (default [""]); directory paths
      resolve to [index] (default [Some "index.html"]).
    - Rejects files larger than [max_file_bytes] (default
      [16 * 1024 * 1024]) with [413 Payload Too Large].
    - Emits [Content-Type], strong [ETag] based on [(mtime, size)],
      [Accept-Ranges: bytes], and honors [If-None-Match] ([304 Not Modified])
      and single-range [Range: bytes=start-end] ([206 Partial Content] or
      [416 Range Not Satisfiable]).
    @raise Invalid_argument if [root] does not exist, is not a directory, or
      [max_file_bytes < 0]. *)
val dir :
  ?prefix:string ->
  ?index:string option ->
  ?cache_control:string ->
  ?max_file_bytes:int ->
  string ->
  Ax_core.Handler.t
