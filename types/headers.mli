
@@ portable

type t : value mod portable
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

val of_list_exn : (string * string) list -> t
(** Like [of_list] but raises [Invalid_argument] on the first invalid field.
    Intended for known-good literal header lists. *)

type field
(** Abstract header field. Users build headers only through [empty],
    [of_list], and [add]; [field] exists solely for the [Http1] parsing
    airlock below. *)

val span_field : bytes -> int -> int -> int -> int -> field
(** [span_field b noff nlen voff vlen] wraps the name span
    [b[noff..noff+nlen)] and value span [b[voff..voff+vlen)] as an
    unvalidated field backed by [b].
    Precondition: all offsets and lengths are within [b] and every span
    satisfies [off + len <= 32767] (signed 16-bit storage; parsers must use
    [of_list] for larger blocks).
    Postcondition: validation is deferred to [of_fields].
    Internal airlock for [Http1.Header_parser]; not part of the user API. *)

val of_fields : field list -> (t, string) result
(** [of_fields fs] validates every field in order (name token, then value
    octets) and returns the header table, preserving field order and
    duplicates. The first invalid field yields the same error string as
    [of_list].
    Internal airlock for [Http1.Header_parser]; not part of the user API. *)

val add : string -> string -> t -> (t, string) result
val append : t -> t -> t
(** [append t1 t2] concatenates the fields of [t1] and [t2] in order:
    every field of [t1] precedes every field of [t2]. Lookup precedence
    is unchanged — [get] scans left to right and returns the first match,
    so names in [t1] shadow equal names in [t2], exactly as if [t2]'s
    pairs had been added onto [t1] one by one with [add]. Both inputs
    are already validated, so no re-validation occurs; prefer [add] for
    single user-supplied pairs. *)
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
