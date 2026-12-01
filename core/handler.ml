type t = Context.t -> Ax_types.Response.t

let apply h ctx =
  Context.assert_valid ctx;
  let resp = h ctx in
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  assert (code >= 100 && code <= 599);
  resp
;;
