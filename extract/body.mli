val raw : ?max_bytes:int -> string Extractor.t
(** [max_bytes] defaults to the request body limit. The body is consumed at
    most once; a second body extractor fails with [Body_consumed]. *)
