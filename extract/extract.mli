type error = Extractor.error
type 'a t = 'a Extractor.t

val run : 'a t -> Core.Context.t -> ('a, error) result

val handle :
  ?on_error:(Extractor.error -> Ax_types.Response.t) ->
  'a Extractor.t ->
  ('a -> Core.Context.t -> Ax_types.Response.t) ->
  Core.Context.t ->
  Ax_types.Response.t
(** [handle ?on_error ext k ctx] runs [ext] against [ctx]; on [Ok v] it
    applies [k v ctx], on [Error e] it renders [on_error e] (default
    [error_response]). Collapses the [run]/[match] boilerplate every
    extractor-backed handler would otherwise repeat. *)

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
module Form = Form
module Combinators = Combinators

include module type of Combinators
