val string : string -> string Extractor.t
val string_opt : string -> string option Extractor.t
val int : string -> int Extractor.t

(** Query values are parsed from [Ax_types.Request.Target.query]; malformed
    percent-encoding fails with [Invalid_format { source = "query" }]. *)
val int_opt : string -> int option Extractor.t
