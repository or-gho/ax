let server_config ~cert ~key =
  match X509.Certificate.decode_pem_multiple cert with
  | Error (`Msg msg) -> Error msg
  | Error _ -> Error "invalid certificate PEM"
  | Ok [] -> Error "empty certificate chain"
  | Ok certs ->
    (match X509.Private_key.decode_pem key with
     | Error (`Msg msg) -> Error msg
     | Error _ -> Error "invalid private key PEM"
     | Ok priv ->
       (match Tls.Config.server ~certificates:(`Single (certs, priv)) () with
        | Ok c -> Ok c
        | Error (`Msg msg) -> Error msg
        | Error _ -> Error "invalid TLS server configuration"))
;;

let write_all tls s off len =
  try
    Tls_unix.write tls s ~off ~len;
    true
  with
  | _ -> false
;;

let drain tls conn obuf =
  let rec loop () =
    if Ax.Io.Connection.readable conn <= 0
    then true
    else (
      let n = Ax.Io.Connection.read_out conn obuf ~off:0 ~len:(Bytes.length obuf) in
      if n <= 0 then true else write_all tls (Bytes.unsafe_to_string obuf) 0 n && loop ())
  in
  loop ()
;;

let serve config app fd =
  match
    try Ok (Tls_unix.server_of_fd config fd) with
    | End_of_file -> Error ()
    | _ -> Error ()
  with
  | Error () ->
    (try Unix.close fd with
     | _ -> ())
  | Ok tls ->
    let conn = Ax.Io.Connection.create app in
    let ibuf = Bytes.create 65536 in
    let obuf = Bytes.create 65536 in
    let rec loop () =
      match
        try Ok (Tls_unix.read tls ibuf) with
        | _ -> Error 0
      with
      | Ok 0 -> ()
      | Ok n ->
        Ax.Io.Connection.feed conn ibuf ~off:0 ~len:n;
        if drain tls conn obuf && Ax.Io.Connection.state conn <> Ax.Io.Connection.Closed
        then loop ()
      | Error _ -> ()
    in
    (try loop () with
     | _ -> ());
    Ax.Io.Connection.close conn;
    (try Tls_unix.close tls with
     | _ -> ())
;;
