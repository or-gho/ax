let default_max_bytes = 1_048_576

let read maxb ctx =
  let body = Ax_types.Request.body (Ax_core.Context.request ctx) in
  let len = Ax_types.Body.length body in
  if len > maxb
  then Error (Extractor.Body_too_large { max_bytes = maxb; actual_bytes = len })
  else (
    match Ax_types.Body.take body with
    | Some s -> Ok s
    | None -> Error (Extractor.Body_consumed { source = "body" }))
;;

let raw ctx = read default_max_bytes ctx
let raw_bounded ~max_bytes ctx = read max_bytes ctx
