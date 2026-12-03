val string : string -> string Extractor.t

(** Header names are compared case-insensitively through [Ax_types.Headers.get]. *)
val string_opt : string -> string option Extractor.t

(** Like [string] but parses the header value as an [int]; missing headers
    raise [Extractor.Missing_field], malformed values raise
    [Extractor.Invalid_format]. *)
val int : string -> int Extractor.t

(** Like [string_opt] but parses a present header value as an [int];
    absent headers yield [None], malformed values raise
    [Extractor.Invalid_format]. *)
val int_opt : string -> int option Extractor.t
