let string name ctx =
  match Ax_core.Context.param ctx name with
  | Some v -> Ok v
  | None -> Error (Extractor.Missing_field { source = "params"; name })
;;

let string_opt name ctx = Ok (Ax_core.Context.param ctx name)

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> Internal.parse_int ~source:"params" name raw
;;

let int_opt name ctx =
  match Ax_core.Context.param ctx name with
  | None -> Ok None
  | Some raw ->
    (match Internal.parse_int ~source:"params" name raw with
     | Ok n -> Ok (Some n)
     | Error e -> Error e)
;;

let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let is_uuid s =
  let n = String.length s in
  let ok i =
    let c = s.[i] in
    if i = 8 || i = 13 || i = 18 || i = 23 then c = '-' else is_hex c
  in
  n = 36
  &&
  let rec go i = i = n || (ok i && go (i + 1)) in
  go 0
;;

let check_uuid name raw =
  if is_uuid raw
  then Ok raw
  else
    Error (Extractor.Invalid_format { source = "params"; name; expected = "uuid"; raw })
;;

let uuid name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> check_uuid name raw
;;

let uuid_opt name ctx =
  match Ax_core.Context.param ctx name with
  | None -> Ok None
  | Some raw ->
    (match check_uuid name raw with
     | Ok v -> Ok (Some v)
     | Error e -> Error e)
;;
