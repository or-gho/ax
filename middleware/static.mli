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
