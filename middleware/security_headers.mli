type config = {
  content_type_options : string option;
  frame_options : string option;
  referrer_policy : string option;
  permissions_policy : string option;
}

val default_config : config
val layer : ?config:config -> unit -> Core.Middleware.t
(** Adds safe default security headers to the response, skipping any header
    the handler already set explicitly. *)

val default : Core.Middleware.t
