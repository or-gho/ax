val string : string -> string Extractor.t

(** Cookies are parsed from the [Cookie] request header only. *)
val string_opt : string -> string option Extractor.t
