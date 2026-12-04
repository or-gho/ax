(** Abstract header multimap. Implementations may use unboxed name/value
    spans internally, but lookup/iteration remain the only public accessors. *)
type t

val empty : t
val validate_name : string -> (unit, string) result
val validate_value : string -> (unit, string) result

(** [of_list fields] preserves field order and duplicate names.
    Precondition: every name/value satisfies [validate_name]/[validate_value].
    Postcondition: [iter] yields exactly [fields] in order.
    Paired airlock: callee validates and returns [Error] on the first invalid
    field; callers must not bypass validation. *)
val of_list : (string * string) list -> (t, string) result

(** Like [of_list] but raises [Invalid_argument] on the first invalid field.
    Intended for known-good literal header lists. *)
val of_list_exn : (string * string) list -> t

(** [add name value t] appends [name: value] after the existing fields,
    preserving order and duplicates. Paired airlock: callee validates the
    pair and returns [Error] without modifying [t] when either is invalid. *)
val add : string -> string -> t -> (t, string) result

(** [append t1 t2] concatenates the fields of [t1] and [t2] in order:
    every field of [t1] precedes every field of [t2]. Lookup precedence
    is unchanged — [get] scans left to right and returns the first match,
    so names in [t1] shadow equal names in [t2], exactly as if [t2]'s
    pairs had been added onto [t1] one by one with [add]. Both inputs
    are already validated, so no re-validation occurs; prefer [add] for
    single user-supplied pairs. *)
val append : t -> t -> t

(** [get h name] returns the first value for [name], compared
    case-insensitively, or [None]. *)
val get : t -> string -> string option

(** [get_all h name] returns every value for [name] in field order,
    compared case-insensitively. *)
val get_all : t -> string -> string list

(** [mem h name] is [get h name <> None]; the comparison is
    case-insensitive and allocation-free. *)
val mem : t -> string -> bool

val iter : (string -> string -> unit) -> t -> unit
val fold : ('acc -> string -> string -> 'acc) -> 'acc -> t -> 'acc

(** Fields as an association list in insertion order. Zero-copy: returns
    the immutable backing list, so hot paths can traverse with plain
    tail-recursive loops instead of allocating fold closures. *)
val to_list : t -> (string * string) list

val length : t -> int
val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
