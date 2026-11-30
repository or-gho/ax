let content_type = "application/x-www-form-urlencoded"

let media_type headers =
  match Ax_types.Headers.get headers "content-type" with
  | None -> None
  | Some ct ->
    let base =
      match String.index_opt ct ';' with
      | Some i -> String.sub ct 0 i
      | None -> ct
    in
    Some (String.lowercase_ascii (String.trim base))

let check_content_type ctx =
  let headers = Ax_types.Request.headers (Core.Context.request ctx) in
  match media_type headers with
  | None ->
    Error (Extractor.Missing_field { source = "form"; name = "content-type" })
  | Some mt when mt <> content_type ->
    Error
      (Extractor.Invalid_format
         {
           source = "form";
           name = "content-type";
           expected = content_type;
           raw = mt;
         })
  | Some _ -> Ok ()

let default_max_bytes = 1_048_576

let pairs ?max_bytes ctx =
  match check_content_type ctx with
  | Error e -> Error e
  | Ok () ->
    let body = Ax_types.Request.body (Core.Context.request ctx) in
    let limit = Option.value max_bytes ~default:default_max_bytes in
    let actual = Ax_types.Body.length body in
    if actual > limit then
      Error (Extractor.Body_too_large { max_bytes = limit; actual_bytes = actual })
    else
      Internal.parse_pairs
        ~source:"form"
        ~sep:'&'
        ~plus_as_space:true
        ~trim:Fun.id
        ~skip_empty:false
        (Ax_types.Body.contents body)

let string ?max_bytes name ctx =
  match pairs ?max_bytes ctx with
  | Error e -> Error e
  | Ok ps ->
    match Internal.find name ps with
    | Some v -> Ok v
    | None ->
      Error (Extractor.Missing_field { source = "form"; name })

let string_opt ?max_bytes name ctx =
  match pairs ?max_bytes ctx with
  | Error e -> Error e
  | Ok ps -> Ok (Internal.find name ps)

let int ?max_bytes name ctx =
  match string ?max_bytes name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int ~source:"form" name raw

let int_opt ?max_bytes name ctx =
  match string_opt ?max_bytes name ctx with
  | Error e -> Error e
  | Ok None -> Ok None
  | Ok (Some raw) ->
    match Internal.parse_int ~source:"form" name raw with
    | Ok n -> Ok (Some n)
    | Error e -> Error e
