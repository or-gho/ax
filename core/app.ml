type t = {
  routes : Handler.t Router.Radix.t;
  middlewares : Middleware.t list;
}

let create () =
  (* [App.t] is fully immutable: route registration returns an updated
     persistent [Router.Radix.t] snapshot, so worker domains can share it
     without locks. *)
  { routes = Router.Radix.create (); middlewares = [] }

let use middleware t =
  { t with middlewares = t.middlewares @ [ middleware ] }

let route m path handler t =
  (match Router.Radix.add t.routes m path handler with
   | Ok routes -> { t with routes }
   | Error msg -> invalid_arg msg)

let get path handler t = route Ax_types.Method.Get path handler t

let post path handler t = route Ax_types.Method.Post path handler t

let put path handler t = route Ax_types.Method.Put path handler t

let delete path handler t = route Ax_types.Method.Delete path handler t

let patch path handler t = route Ax_types.Method.Patch path handler t

let head path handler t = route Ax_types.Method.Head path handler t

let options path handler t = route Ax_types.Method.Options path handler t

let dispatch t handler params req =
  let ctx = Context.create req params in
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
