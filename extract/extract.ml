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

module Extractor = Extractor
module Params = Params
module Query = Query
module Headers = Headers
module Cookies = Cookies
module Body = Body
module Json = Json
module Combinators = Combinators

include Combinators
