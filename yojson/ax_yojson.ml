let truncate s =
  let n = String.length s in
  if n <= 120 then s else String.sub s 0 117 ^ "..."
;;

let body ?max_bytes decode ctx =
  let raw =
    match max_bytes with
    | Some n -> Ax.Extract.Body.raw_bounded ~max_bytes:n ctx
    | None -> Ax.Extract.Body.raw ctx
  in
  match raw with
  | Error e -> Error e
  | Ok s ->
    (match
       try Ok (Yojson.Safe.from_string s) with
       | Yojson.Json_error msg -> Error msg
     with
     | Error msg -> Error (Ax.Extract.Extractor.Malformed_json msg)
     | Ok json ->
       (match decode json with
        | Ok v -> Ok v
        | Error msg ->
          Error
            (Ax.Extract.Extractor.Invalid_format
               { source = "json"
               ; name = "body"
               ; expected = "decoder accepted value (" ^ msg ^ ")"
               ; raw = truncate s
               })))
;;

let json ?status ?headers value =
  Ax.Types.Response.json ?status ?headers (Yojson.Safe.to_string value)
;;
