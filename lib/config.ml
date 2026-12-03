type t =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; tls : Ax_io.Tls.config option
  ; workers : int
  ; max_upgraded_connections : int
  ; stream_bodies : bool
  }

let default =
  { host = "127.0.0.1"
  ; port = 8080
  ; max_header_bytes = 16384
  ; max_body_bytes = 10485760
  ; read_timeout_ms = 5000
  ; write_timeout_ms = 5000
  ; idle_timeout_ms = 60000
  ; shutdown_grace_ms = 10000
  ; tls = None
  ; workers = max 1 (Domain.recommended_domain_count ())
  ; max_upgraded_connections = 256
  ; stream_bodies = false
  }
;;

let validate config =
  if config.port < 0 || config.port > 65535
  then Error "port must be in 0..65535"
  else if config.max_header_bytes <= 0
  then Error "max_header_bytes must be positive"
  else if config.max_body_bytes < 0
  then Error "max_body_bytes must be >= 0"
  else if config.read_timeout_ms <= 0
  then Error "read_timeout_ms must be positive"
  else if config.write_timeout_ms <= 0
  then Error "write_timeout_ms must be positive"
  else if config.idle_timeout_ms < 0
  then Error "idle_timeout_ms must be >= 0 (0 disables)"
  else if config.shutdown_grace_ms < 0
  then Error "shutdown_grace_ms must be >= 0"
  else if config.workers < 1
  then Error "workers must be >= 1"
  else if config.max_upgraded_connections < 0
  then Error "max_upgraded_connections must be >= 0"
  else Ok config
;;

let stream_bodies config = config.stream_bodies
let with_stream_bodies b config = { config with stream_bodies = b }
