let default_max_bytes = 1_048_576

let raw ?max_bytes ctx =
  let maxb =
    match max_bytes with Some n -> n | None -> default_max_bytes
  in
  let body = Ax_types.Request.body (Core.Context.request ctx) in
  let len = Ax_types.Body.length body in
  if len > maxb then
    Error (Extractor.Body_too_large { max_bytes = maxb; actual_bytes = len })
  else
    match Ax_types.Body.take body with
    | Some s -> Ok s
    | None -> Error (Extractor.Body_consumed { source = "body" })
