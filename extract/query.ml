let pairs ctx =
  let query =
    Ax_types.Request.Target.query (Ax_types.Request.target (Ax_core.Context.request ctx))
  in
  Internal.parse_pairs
    ~source:"query"
    ~sep:'&'
    ~plus_as_space:true
    ~trim:Fun.id
    ~skip_empty:false
    query
;;

let string name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps ->
    (match Internal.find name ps with
     | Some v -> Ok v
     | None -> Error (Extractor.Missing_field { source = "query"; name }))
;;

let string_opt name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps -> Ok (Internal.find name ps)
;;

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int ~source:"query" name raw
;;

let int_opt name ctx =
  match string_opt name ctx with
  | Error e -> Error e
  | Ok None -> Ok None
  | Ok (Some raw) ->
    (match Internal.parse_int ~source:"query" name raw with
     | Ok n -> Ok (Some n)
     | Error e -> Error e)
;;
