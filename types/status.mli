
@@ portable

type class_ =
  | Informational
  | Success
  | Redirection
  | Client_error
  | Server_error

type t : value mod portable contended

(** [make code reason] returns [Some status] iff [100 <= code <= 599].
    Postcondition: [code (make c r) = c] and [reason (make c r) = r].
    Paired airlock: callee asserts the range invariant; callers must not
    construct statuses outside it. *)
val make : int -> string -> t option

val code : t -> int
val reason : t -> string
val to_int : t -> int

(** [of_int code] returns [Some status] iff [100 <= code <= 599], using the
    canonical reason phrase when known and [""] otherwise. *)
val of_int : int -> t option

val classify : t -> class_
val ok : t
val created : t
val accepted : t
val found : t
val see_other : t
val temporary_redirect : t
val permanent_redirect : t
val no_content : t
val bad_request : t
val unauthorized : t
val forbidden : t
val not_found : t
val method_not_allowed : t
val payload_too_large : t
val unprocessable_entity : t
val too_many_requests : t
val internal_error : t
val service_unavailable : t
val pp : Format.formatter -> t -> unit
val to_debug_string : t -> string
