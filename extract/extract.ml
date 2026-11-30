type error = Extractor.error
type 'a t = 'a Extractor.t

let run = Extractor.run

module Extractor = Extractor
module Params = Params
module Query = Query
module Headers = Headers
module Cookies = Cookies
module Body = Body
module Json = Json
module Combinators = Combinators
module Syntax = Combinators

include Combinators
