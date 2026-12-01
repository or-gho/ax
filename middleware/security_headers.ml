type config =
  { content_type_options : string option
  ; frame_options : string option
  ; referrer_policy : string option
  ; permissions_policy : string option
  }

let default_config =
  { content_type_options = Some "nosniff"
  ; frame_options = Some "DENY"
  ; referrer_policy = Some "strict-origin-when-cross-origin"
  ; permissions_policy = Some "geolocation=(), microphone=(), camera=()"
  }
;;

let put_if_absent name value headers =
  if Ax_types.Headers.mem headers name
  then headers
  else (
    match Ax_types.Headers.add name value headers with
    | Ok h -> h
    | Error _ -> headers)
;;

let fields c =
  [ "x-content-type-options", c.content_type_options
  ; "x-frame-options", c.frame_options
  ; "referrer-policy", c.referrer_policy
  ; "permissions-policy", c.permissions_policy
  ]
;;

let apply config headers =
  List.fold_left
    (fun h (n, v) ->
       match v with
       | Some s -> put_if_absent n s h
       | None -> h)
    headers
    (fields config)
;;

let layer ?(config = default_config) () inner ctx =
  let resp = inner ctx in
  let h = apply config (Ax_types.Response.headers resp) in
  Ax_types.Response.make
    ~version:(Ax_types.Response.version resp)
    (Ax_types.Response.status resp)
    h
    (Ax_types.Response.body resp)
;;

let default = layer ()
