let string name ctx =
  match Core.Context.param ctx name with
  | Some v -> Ok v
  | None -> Error (Extractor.Missing_field { source = "params"; name })

let string_opt name ctx = Ok (Core.Context.param ctx name)

let parse_int source name raw =
  match (try Ok (int_of_string raw) with _ -> Error ()) with
  | Ok n -> Ok n
  | Error () ->
    Error
      (Extractor.Invalid_format
         { source; name; expected = "int"; raw })

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> parse_int "params" name raw

let is_hex c =
  (c >= '0' && c <= '9')
  || (c >= 'a' && c <= 'f')
  || (c >= 'A' && c <= 'F')

let is_uuid s =
  let n = String.length s in
  let ok i =
    let c = s.[i] in
    if i = 8 || i = 13 || i = 18 || i = 23 then c = '-' else is_hex c
  in
  n = 36 && (let rec go i = i = n || (ok i && go (i + 1)) in go 0)

let uuid name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw ->
    if is_uuid raw then Ok raw
    else
      Error
        (Extractor.Invalid_format
           { source = "params"; name; expected = "uuid"; raw })
