@@ portable

type t : value mod portable

type segment =
  | Static of string
  | Param of string
  | Wildcard

(** Compiles a route pattern such as ["/users/:id"]. *)
val compile : string -> (t, string) result

(** Structural view of a compiled pattern, in match order. Lets sibling
    router implementations ([Ax_router.Radix]) share [compile]'s grammar and
    validation instead of re-parsing pattern sources. *)
val segments : t -> segment list

(** Splits a request path into raw segments with the same rule used for
    patterns: ["/a/b" -> ["a"; "b"]], ["/" -> [""]].
    Precondition: the path starts with ["/"]. *)
val split_path : string -> string list

(** Returns the captured path parameters on a path match, [None] otherwise.
    Paired airlock: callee asserts captures correspond to the same segments
    that matched; caller ([core` dispatch]) must treat [None] as no match. *)
val match_path : t -> string -> Params.t option

val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
