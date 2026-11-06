type route_result =
  | Route_match of Handler.t * Router.Params.t
  | Route_no_match
  | Route_method_not_allowed of Ax_types.Method.t list

type routes = {
  add : Ax_types.Method.t -> string -> Handler.t -> (unit, string) result;
  lookup : Ax_types.Method.t -> string -> route_result;
}

type t = {
  routes : routes;
  mutable middlewares : Middleware.t list;
}

let create ?router () =
  let packed =
    match router with
    | Some r -> r
    | None -> (module Router.Simple : Router.S)
  in
  let module R = (val packed : Router.S) in
  let table = (R.create () : Handler.t R.t) in
  let routes = {
    add =
      (fun m path handler ->
        match R.add table m path handler with
        | Ok _ -> Ok ()
        | Error msg -> Error msg);
    lookup =
      (fun m path ->
        match R.lookup table m path with
        | R.Match (handler, params) -> Route_match (handler, params)
        | R.No_match -> Route_no_match
        | R.Method_not_allowed methods -> Route_method_not_allowed methods);
  }
  in
  { routes; middlewares = [] }

let use t middleware =
  t.middlewares <- t.middlewares @ [ middleware ];
  t

let route t m path handler =
  (match t.routes.add m path handler with
   | Ok () -> t
   | Error msg -> invalid_arg msg)

let get t path handler = route t Ax_types.Method.Get path handler

let post t path handler = route t Ax_types.Method.Post path handler

let put t path handler = route t Ax_types.Method.Put path handler

let delete t path handler = route t Ax_types.Method.Delete path handler

let handle t req =
  match
    t.routes.lookup
      (Ax_types.Request.method_ req)
      (Ax_types.Request.Target.path (Ax_types.Request.target req))
  with
  | Route_no_match -> Error_handling.not_found ()
  | Route_method_not_allowed methods -> Error_handling.method_not_allowed methods
  | Route_match (handler, params) ->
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
