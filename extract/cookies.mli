val get : string -> string Extractor.t
val get_opt : string -> string option Extractor.t
(** Cookies are parsed from the [Cookie] request header only. *)
