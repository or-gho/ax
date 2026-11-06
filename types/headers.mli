type t
(** Abstract header multimap. Implementations may use unboxed name/value
    spans internally, but lookup/iteration remain the only public accessors. *)

val empty : t

val validate_name : string -> (unit, string) result
val validate_value : string -> (unit, string) result

val of_list : (string * string) list -> (t, string) result
(** [of_list fields] preserves field order and duplicate names.
    Precondition: every name/value satisfies [validate_name]/[validate_value].
    Postcondition: [iter] yields exactly [fields] in order.
    Paired airlock: callee validates and returns [Error] on the first invalid
    field; callers must not bypass validation. *)

val add : string -> string -> t -> (t, string) result
val get : t -> string -> string option
(** [get h name] returns the first value for [name], compared
    case-insensitively, or [None]. *)

val get_all : t -> string -> string list
val mem : t -> string -> bool
val iter : (string -> string -> unit) -> t -> unit
val fold : ('acc -> string -> string -> 'acc) -> 'acc -> t -> 'acc
val length : t -> int

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
