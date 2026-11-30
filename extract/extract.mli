type error = Extractor.error
type 'a t = 'a Extractor.t

val run : 'a t -> Core.Context.t -> ('a, error) result

module Extractor = Extractor
module Params = Params
module Query = Query
module Headers = Headers
module Cookies = Cookies
module Body = Body
module Json = Json
module Combinators = Combinators
module Syntax = Combinators

include module type of Combinators
