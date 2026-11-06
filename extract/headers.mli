val get : string -> string Extractor.t
val get_opt : string -> string option Extractor.t
(** Header names are compared case-insensitively through [Ax_types.Headers.get]. *)
