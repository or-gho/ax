let unauthorized () =
  Ax_types.Response.make
    Ax_types.Status.unauthorized
    Ax_types.Headers.empty
    (Ax_types.Body.of_string "Unauthorized")
;;

let bearer ~key ~verify inner ctx =
  let req = Ax_core.Context.request ctx in
  let token =
    match Ax_types.Headers.get (Ax_types.Request.headers req) "authorization" with
    | Some v when String.length v > 7 ->
      let scheme = String.sub v 0 7 in
      if String.lowercase_ascii scheme = "bearer "
      then Some (String.sub v 7 (String.length v - 7))
      else None
    | _ -> None
  in
  match token with
  | None -> unauthorized ()
  | Some tok ->
    (match verify tok with
     | Ok principal -> inner (Ax_core.Context.set ctx key principal)
     | Error resp -> resp)
;;
