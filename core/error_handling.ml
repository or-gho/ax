let respond status headers body =
  Ax_types.Response.make status headers (Ax_types.Body.of_string body)
;;

let not_found () =
  respond Ax_types.Status.not_found Ax_types.Headers.empty "404 Not Found"
;;

let method_not_allowed methods =
  let allow = String.concat ", " (List.map Ax_types.Method.to_string methods) in
  let headers =
    match Ax_types.Headers.of_list [ "allow", allow ] with
    | Ok h -> h
    | Error _ -> Ax_types.Headers.empty
  in
  respond Ax_types.Status.method_not_allowed headers "405 Method Not Allowed"
;;

let gateway_timeout =
  Option.value
    ~default:Ax_types.Status.internal_error
    (Ax_types.Status.make 504 "Gateway Timeout")
;;

let of_error = function
  | Ax_types.Error.Malformed_request _ ->
    respond Ax_types.Status.bad_request Ax_types.Headers.empty "400 Bad Request"
  | Ax_types.Error.Body_too_large _ ->
    respond
      Ax_types.Status.payload_too_large
      Ax_types.Headers.empty
      "413 Payload Too Large"
  | Ax_types.Error.Timeout _ ->
    respond gateway_timeout Ax_types.Headers.empty "504 Gateway Timeout"
  | Ax_types.Error.Io _ | Ax_types.Error.Internal _ ->
    respond
      Ax_types.Status.internal_error
      Ax_types.Headers.empty
      "500 Internal Server Error"
;;

let of_exception _exn =
  respond
    Ax_types.Status.internal_error
    Ax_types.Headers.empty
    "500 Internal Server Error"
;;
