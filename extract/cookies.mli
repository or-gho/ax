val string : string -> string Extractor.t

(** Cookies are parsed from the [Cookie] request header only. *)
val string_opt : string -> string option Extractor.t

(** Extracts cookie [name] and parses it as an integer, returning an error if
    missing or malformed. *)
val int : string -> int Extractor.t

(** Extracts cookie [name] as [Some n] if present and valid, [None] if absent,
    or an error if present but not a valid integer. *)
val int_opt : string -> int option Extractor.t
