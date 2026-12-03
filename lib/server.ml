let to_io_config (valid : Config.t) =
  { Ax_io.Server.host = valid.host
  ; port = valid.port
  ; max_header_bytes = valid.max_header_bytes
  ; max_body_bytes = valid.max_body_bytes
  ; read_timeout_ms = valid.read_timeout_ms
  ; write_timeout_ms = valid.write_timeout_ms
  ; idle_timeout_ms = valid.idle_timeout_ms
  ; shutdown_grace_ms = valid.shutdown_grace_ms
  ; shutdown_timeout_ms = valid.shutdown_timeout_ms
  ; tls = valid.tls
  ; workers = valid.workers
  ; ws_ping_interval_ms = valid.ws_ping_interval_ms
  ; ws_pong_timeout_ms = valid.ws_pong_timeout_ms
  ; max_ws_connections = valid.max_ws_connections
  ; max_upgraded_connections = valid.max_upgraded_connections
  ; stream_bodies = valid.stream_bodies
  }
;;

let run_with_config ?(shutdown = fun () -> false) ?config app =
  let cfg =
    match config with
    | Some c -> c
    | None -> Config.default
  in
  match Config.validate cfg with
  | Error msg -> Error msg
  | Ok valid ->
    (match Ax_io.Server.serve ~shutdown (to_io_config valid) app with
     | Ok () -> Ok ()
     | Error e ->
       Error (Printf.sprintf "%s: %s" (Ax_types.Error.kind e) (Ax_types.Error.message e)))
;;

let run_until ?(shutdown = fun () -> false) ?config ~stop app =
  let cfg =
    match config with
    | Some c -> c
    | None -> Config.default
  in
  match Config.validate cfg with
  | Error msg -> Error msg
  | Ok valid ->
    (match
       Ax_io.Server.run_until ~shutdown ~stop (to_io_config valid) app
     with
     | Ok () -> Ok ()
     | Error e ->
       Error
         (Printf.sprintf "%s: %s" (Ax_types.Error.kind e) (Ax_types.Error.message e)))
;;

let run ?config app = run_with_config ?config app
