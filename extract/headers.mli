val string : string -> string Extractor.t
val string_opt : string -> string option Extractor.t
(** Header names are compared case-insensitively through [Ax_types.Headers.get]. *)
