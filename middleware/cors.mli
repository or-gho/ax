type config =
  { allowed_origins : string list
  ; allowed_methods : Ax_types.Method.t list
  ; allowed_headers : string list
  ; max_age_seconds : int option
  }

val default : config

(** Contract: preserves handler status/body on non-OPTIONS requests; valid
    preflight OPTIONS requests short-circuit with 204 No Content. *)
val make : ?config:config -> unit -> Ax_core.Middleware.t
