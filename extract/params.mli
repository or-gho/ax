val string : string -> string Extractor.t
val string_opt : string -> string option Extractor.t
val int : string -> int Extractor.t
val int_opt : string -> int option Extractor.t
val uuid : string -> string Extractor.t

(** Path parameters come from [Ax_core.Context.param]; missing names fail with
    [Missing_field { source = "params" }]. *)
val uuid_opt : string -> string option Extractor.t
