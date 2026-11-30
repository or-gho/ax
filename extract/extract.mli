type error = Extractor.error
type 'a t = 'a Extractor.t

val run : 'a t -> Core.Context.t -> ('a, error) result

val error_response : Extractor.error -> Ax_types.Response.t
(** Renders an extractor failure as a [400 Bad Request] response
    ([413 Payload Too Large] for [Body_too_large]), with the error
    description as the plain-text body. *)

module Extractor = Extractor
module Params = Params
module Query = Query
module Headers = Headers
module Cookies = Cookies
module Body = Body
module Json = Json
module Combinators = Combinators

include module type of Combinators
