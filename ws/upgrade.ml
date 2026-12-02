let must_status code reason =
  match Ax_types.Status.make code reason with
  | Some s -> s
  | None -> assert false
;;

let attach ?limits ?subprotocol handler accept =
  let resp = Handshake.response ?subprotocol accept in
  Ax_types.Response.with_upgrade (fun tr -> handler (Conn.of_transport ?limits tr)) resp
;;

let upgrade ?limits ?subprotocols handler req =
  match Handshake.validate req with
  | Handshake.Bad_request msg ->
    Ax_types.Response.text ~status:Ax_types.Status.bad_request msg
  | Handshake.Upgrade_required ->
    Ax_types.Response.with_header
      "sec-websocket-version"
      "13"
      (Ax_types.Response.text
         ~status:(must_status 426 "Upgrade Required")
         "Upgrade Required")
  | Handshake.Accept accept ->
    let supported =
      match subprotocols with
      | Some (_ :: _ as l) -> l
      | _ -> []
    in
    if supported = []
    then attach ?limits handler accept
    else (
      match Handshake.select_subprotocol supported req with
      | Ok sp -> attach ?limits ?subprotocol:sp handler accept
      | Error msg -> Ax_types.Response.text ~status:Ax_types.Status.bad_request msg)
;;
