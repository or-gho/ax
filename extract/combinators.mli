val ( let* ) : 'a Extractor.t -> ('a -> 'b Extractor.t) -> 'b Extractor.t
(** Monadic bind: the callback must return another extractor. *)

val ( let+ ) : 'a Extractor.t -> ('a -> 'b) -> 'b Extractor.t
(** Map: the callback is pure; its result is lifted into [Ok]. *)

val ( and+ ) : 'a Extractor.t -> 'b Extractor.t -> ('a * 'b) Extractor.t
(** Applicative product: both extractors run; the first error wins. *)
