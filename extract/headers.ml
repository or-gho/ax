let string name ctx =
  let headers = Ax_types.Request.headers (Core.Context.request ctx) in
  match Ax_types.Headers.get headers name with
  | Some v -> Ok v
  | None -> Error (Extractor.Missing_field { source = "headers"; name })

let string_opt name ctx =
  Ok
    (Ax_types.Headers.get
       (Ax_types.Request.headers (Core.Context.request ctx))
       name)
