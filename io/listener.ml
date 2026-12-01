type t =
  { sock : Unix.file_descr
  ; port : int
  ; mutable closed : bool
  }

let io_error msg = Error (Ax_types.Error.Io { message = msg })

let create ~host ~port =
  try
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt sock Unix.SO_REUSEADDR true;
    let addr = Unix.inet_addr_of_string host in
    Unix.bind sock (Unix.ADDR_INET (addr, port));
    Unix.listen sock 128;
    let bound = Unix.getsockname sock in
    let actual_port =
      match bound with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> port
    in
    Ok { sock; port = actual_port; closed = false }
  with
  | Unix.Unix_error (e, _, _) ->
    io_error (Printf.sprintf "%s: %s" (Unix.error_message e) host)
  | Invalid_argument _ -> io_error ("invalid host: " ^ host)
;;

let port t = t.port

let accept t =
  if t.closed
  then io_error "listener closed"
  else (
    match
      try Ok (Unix.accept t.sock) with
      | Unix.Unix_error (e, _, _) -> io_error (Unix.error_message e)
    with
    | Ok (fd, _) -> Ok fd
    | Error _ as e -> e)
;;

let close t =
  if not t.closed
  then (
    t.closed <- true;
    Unix.close t.sock)
;;
