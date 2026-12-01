type config =
  { cert_file : string
  ; key_file : string
  }

val validate : config -> (config, string) result

(** Phase 1 contract: TLS is an explicit placeholder. [Ax_io.Server.serve] must
    reject [Some _] tls config with [Ax_types.Error.Internal] until the TLS
    transport is implemented. *)
