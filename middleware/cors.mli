type config = {
  allowed_origins : string list;
  allowed_methods : Ax_types.Method.t list;
  allowed_headers : string list;
  max_age_seconds : int option;
}

val default : config
val make : ?config:config -> unit -> Core.Middleware.t
(** Contract: preserves handler status/body on non-OPTIONS requests; valid
    preflight OPTIONS requests short-circuit with 204 No Content. *)
