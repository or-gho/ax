type error = Extractor.error
type 'a t = 'a Extractor.t

let run = Extractor.run

let error_response e =
  let status =
    match e with
    | Extractor.Body_too_large _ -> Ax_types.Status.payload_too_large
    | _ -> Ax_types.Status.bad_request
  in
  Ax_types.Response.text ~status (Extractor.to_string e)
;;

let handle ?on_error extract k ctx =
  let on_error =
    match on_error with
    | Some f -> f
    | None -> error_response
  in
  match run extract ctx with
  | Ok v -> k v ctx
  | Error e -> on_error e
;;

module Extractor = Extractor
module Params = Params
module Query = Query
module Headers = Headers
module Cookies = Cookies
module Body = Body
module Json = Json
module Form = Form
module Multipart = Multipart
module Combinators = Combinators
include Combinators
