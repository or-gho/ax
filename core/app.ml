type t = {
  routes : Handler.t Router.Radix.t;
  middlewares : Middleware.t list;
}

let create ?router () =
  (* [App.t] is fully immutable: route registration returns an updated
     persistent [Router.Radix.t] snapshot, so worker domains can share it
     without locks. The optional router argument is retained for source
     compatibility; lookup always uses the radix trie. *)
  let _ = router in
  { routes = Router.Radix.create (); middlewares = [] }

let use t middleware =
  { t with middlewares = t.middlewares @ [ middleware ] }

let route t m path handler =
  (match Router.Radix.add t.routes m path handler with
   | Ok routes -> { t with routes }
   | Error msg -> invalid_arg msg)

let get t path handler = route t Ax_types.Method.Get path handler

let post t path handler = route t Ax_types.Method.Post path handler

let put t path handler = route t Ax_types.Method.Put path handler

let delete t path handler = route t Ax_types.Method.Delete path handler

let dispatch t handler params req =
  let ctx = Context.create req params in
  Context.assert_valid ctx;
  let responder =
    Middleware.chain t.middlewares (fun c -> Handler.apply handler c)
  in
  (try
     let resp = responder ctx in
     let code = Ax_types.Status.code (Ax_types.Response.status resp) in
     assert (code >= 100 && code <= 599);
     resp
   with exn -> Error_handling.of_exception exn)

let handle t req =
  match
    Router.Radix.lookup t.routes
      (Ax_types.Request.method_ req)
      (Ax_types.Request.Target.path (Ax_types.Request.target req))
  with
  | Router.Radix.No_match -> Error_handling.not_found ()
  | Router.Radix.Method_not_allowed methods ->
    Error_handling.method_not_allowed methods
  | Router.Radix.Match (handler, params) -> dispatch t handler params req
