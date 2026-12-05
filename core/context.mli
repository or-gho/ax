(** Request-scoped context. It is strictly limited to one request/handler
    invocation: it must not be retained after [Handler.t] returns, keeping the
    contract compatible with future OxCaml [@ local] stack allocations. *)
type t

type 'a key

(** [create request params] starts with the shared empty state: no witness
    map or association list is allocated until middleware first calls [set]. *)
val create : Ax_types.Request.t -> Ax_router.Params.t -> t

val create_key : string -> 'a key
val request : t -> Ax_types.Request.t

(** Convenience accessor for a request header ([Headers.get] on
    [Request.headers]); typed extraction stays in [Extract]. *)
val header : t -> string -> string option

val param : t -> string -> string option
val params : t -> (string * string) list
val get : t -> 'a key -> 'a option

(** [set] returns a new context; the original is unchanged. *)
val set : t -> 'a key -> 'a -> t

(** Diagnostic label supplied to [create_key]; two keys may share a name. *)
val key_name : 'a key -> string

(** Asserts the context invariants used across dispatch/middleware:
    request/params are present and state keys are type-safe by construction. *)
val assert_valid : t -> unit
