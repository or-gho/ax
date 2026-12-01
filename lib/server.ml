let run ?config app =
  let cfg =
    match config with
    | Some c -> c
    | None -> Config.default
  in
  match Config.validate cfg with
  | Error msg -> Error msg
  | Ok valid ->
    let io_config =
      { Ax_io.Server.host = valid.host
      ; port = valid.port
      ; max_header_bytes = valid.max_header_bytes
      ; max_body_bytes = valid.max_body_bytes
      ; read_timeout_ms = valid.read_timeout_ms
      ; write_timeout_ms = valid.write_timeout_ms
      ; tls = valid.tls
      ; workers = valid.workers
      }
    in
    (match Ax_io.Server.serve io_config app with
     | Ok () -> Ok ()
     | Error e ->
       Error (Printf.sprintf "%s: %s" (Ax_types.Error.kind e) (Ax_types.Error.message e)))
;;
