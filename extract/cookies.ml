let pairs ctx =
  let headers = Ax_types.Request.headers (Ax_core.Context.request ctx) in
  match Ax_types.Headers.get headers "cookie" with
  | None -> Ok []
  | Some header ->
    Internal.parse_pairs
      ~source:"cookies"
      ~sep:';'
      ~plus_as_space:false
      ~trim:Internal.trim
      ~skip_empty:true
      header
;;

let string name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps ->
    (match Internal.find name ps with
     | Some v -> Ok v
     | None -> Error (Extractor.Missing_field { source = "cookies"; name }))
;;

let string_opt name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps -> Ok (Internal.find name ps)
;;

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int ~source:"cookies" name raw
;;

let int_opt name ctx =
  match string_opt name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int_opt ~source:"cookies" name raw
;;
