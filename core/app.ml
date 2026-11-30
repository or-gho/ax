type route = {
  method_ : Ax_types.Method.t;
  source : string;
  pattern : Router.Path_pattern.t;
  handler : Handler.t;
}

type t = {
  routes : route list;
  middlewares : Middleware.t list;
}

let create ?router () =
  (* Dispatch matches over the immutable [routes] snapshot, so route state is
     frozen at registration. The optional router argument is retained for
     source compatibility. *)
  let _ = router in
  { routes = []; middlewares = [] }

let use t middleware =
  { t with middlewares = t.middlewares @ [ middleware ] }

let route t m path handler =
  match Router.Path_pattern.compile path with
  | Error msg -> invalid_arg msg
  | Ok pattern ->
    if List.exists (fun r -> r.method_ = m && r.source = path) t.routes then
      invalid_arg "duplicate route"
    else { t with routes = t.routes @ [{ method_ = m; source = path; pattern; handler }] }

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
  let method_ = Ax_types.Request.method_ req in
  let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
  let matches =
    List.filter_map
      (fun r ->
        match Router.Path_pattern.match_path r.pattern path with
        | Some params -> Some (r, params)
        | None -> None)
      t.routes
  in
  match List.find_opt (fun (r, _) -> r.method_ = method_) matches with
  | Some (r, params) -> dispatch t r.handler params req
  | None ->
    match matches with
    | [] -> Error_handling.not_found ()
    | _ ->
      let allowed =
        matches |> List.map (fun (r, _) -> r.method_) |> List.sort_uniq compare
      in
      Error_handling.method_not_allowed allowed
