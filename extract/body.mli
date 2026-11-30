val raw : string Extractor.t
(** Reads the raw request body with the default size limit. The body is
    consumed at most once; a second body extractor fails with
    [Body_consumed]. *)

val raw_bounded : max_bytes:int -> string Extractor.t
(** Like [raw] but rejects bodies larger than [max_bytes] with
    [Body_too_large]. *)
