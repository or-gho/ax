let string name ctx =
  let headers = Ax_types.Request.headers (Ax_core.Context.request ctx) in
  match Ax_types.Headers.get headers name with
  | Some v -> Ok v
  | None -> Error (Extractor.Missing_field { source = "headers"; name })
;;

let string_opt name ctx =
  Ok (Ax_types.Headers.get (Ax_types.Request.headers (Ax_core.Context.request ctx)) name)
;;

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int ~source:"headers" name raw
;;

let int_opt name ctx =
  Internal.parse_int_opt
    ~source:"headers"
    name
    (Ax_types.Headers.get (Ax_types.Request.headers (Ax_core.Context.request ctx)) name)
;;
