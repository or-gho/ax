type secret = { key : string }

let truncate s =
  let n = String.length s in
  if n <= 120 then s else String.sub s 0 117 ^ "..."
;;

let secret_of_string s =
  if String.length s < 32
  then invalid_arg "Signed_cookie.secret_of_string: key must be >= 32 bytes";
  { key = s }
;;

let mac key value = Digestif.SHA256.hmac_string ~key value
let sign sec value = value ^ "." ^ Digestif.SHA256.to_hex (mac sec.key value)

let verify sec signed =
  match String.rindex_opt signed '.' with
  | None -> None
  | Some i ->
    let value = String.sub signed 0 i in
    let tag = String.sub signed (i + 1) (String.length signed - i - 1) in
    (match Digestif.SHA256.of_hex_opt tag with
     | None -> None
     | Some expected ->
       if Digestif.SHA256.equal expected (mac sec.key value) then Some value else None)
;;

let extract ~secret name ctx =
  match Ax.Extract.Cookies.string name ctx with
  | Error e -> Error e
  | Ok signed ->
    (match verify secret signed with
     | Some value -> Ok value
     | None ->
       Error
         (Ax.Extract.Extractor.Invalid_format
            { source = "cookies"
            ; name
            ; expected = "valid signature"
            ; raw = truncate signed
            }))
;;
