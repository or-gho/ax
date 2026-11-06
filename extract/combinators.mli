val ( let* ) : 'a Extractor.t -> ('a -> 'b Extractor.t) -> 'b Extractor.t
val ( let+ ) : 'a Extractor.t -> ('a -> 'b) -> 'b Extractor.t
val ( and+ ) : 'a Extractor.t -> 'b Extractor.t -> ('a * 'b) Extractor.t
