type t
(** Request-scoped context. It is strictly limited to one request/handler
    invocation: it must not be retained after [Handler.t] returns, keeping the
    contract compatible with future OxCaml [@ local] stack allocations. *)
type 'a key

val create : Ax_types.Request.t -> Router.Params.t -> t
val create_key : string -> 'a key
val request : t -> Ax_types.Request.t
val header : t -> string -> string option
(** Convenience accessor for a request header ([Headers.get] on
    [Request.headers]); typed extraction stays in [Extract]. *)
val param : t -> string -> string option
val params : t -> (string * string) list
val get : t -> 'a key -> 'a option
val set : t -> 'a key -> 'a -> t
(** [set] returns a new context; the original is unchanged. *)
val key_name : 'a key -> string
(** Diagnostic label supplied to [create_key]; two keys may share a name. *)

val assert_valid : t -> unit
(** Asserts the context invariants used across dispatch/middleware:
    request/params are present and state keys are type-safe by construction. *)
