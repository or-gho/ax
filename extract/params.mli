val string : string -> string Extractor.t
val string_opt : string -> string option Extractor.t
val int : string -> int Extractor.t
val uuid : string -> string Extractor.t
(** Path parameters come from [Core.Context.param]; missing names fail with
    [Missing_field { source = "params" }]. *)
