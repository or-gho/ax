type t = {
  routes : Handler.t Router.Radix.t;
  (* [pipeline] is the middleware chain pre-composed as a single
     [Handler.t -> Handler.t] transformer; [specs] remembers raw route
     handlers so [use] can rebuild the radix with every route wrapped by
     the extended pipeline. The radix therefore stores fully-composed
     responders and [handle] performs zero per-request composition. *)
  pipeline : Handler.t -> Handler.t;
  specs : (Ax_types.Method.t * string * Handler.t) list;
}

let wrap pipeline handler = pipeline (Handler.apply handler)

let build pipeline specs =
  List.fold_left
    (fun r (m, path, handler) ->
      match Router.Radix.add r m path (wrap pipeline handler) with
      | Ok r -> r
      | Error _ -> assert false (* specs were validated at registration *)
    )
    (Router.Radix.create ())
    specs

let create () =
  (* [App.t] is fully immutable: route registration returns an updated
     persistent [Router.Radix.t] snapshot, so worker domains can share it
     without locks. *)
  { routes = Router.Radix.create (); pipeline = Fun.id; specs = [] }

let use middleware t =
  let pipeline = fun h -> t.pipeline (middleware h) in
  { t with pipeline; routes = build pipeline t.specs }

let route m path handler t =
  let wrapped = wrap t.pipeline handler in
  (match Router.Radix.add t.routes m path wrapped with
   | Ok routes -> { t with routes; specs = t.specs @ [ (m, path, handler) ] }
   | Error msg -> invalid_arg msg)

let get path handler t = route Ax_types.Method.Get path handler t

let post path handler t = route Ax_types.Method.Post path handler t

let put path handler t = route Ax_types.Method.Put path handler t

let delete path handler t = route Ax_types.Method.Delete path handler t

let patch path handler t = route Ax_types.Method.Patch path handler t

let head path handler t = route Ax_types.Method.Head path handler t

let options path handler t = route Ax_types.Method.Options path handler t

let dispatch wrapped params req =
  let ctx = Context.create req params in
  (try
     let resp = wrapped ctx in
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
  | Router.Radix.Match (wrapped, params) -> dispatch wrapped params req
