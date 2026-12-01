type route =
  { method_ : Ax_types.Method.t
  ; path : string
  ; endpoint : Handler.t
  }

type t =
  { routes : Handler.t Ax_router.Radix.t
  ; (* [pipeline] is the middleware chain pre-composed as a single
     [Handler.t -> Handler.t] transformer; [rev_routes] remembers each
     route's endpoint — the handler fully composed by any nested scopes but
     excluding this app's own pipeline — so [use] can rebuild the radix with
     every route wrapped by the extended pipeline in O(routes). The radix
     therefore stores fully-composed responders and [handle] performs zero
     per-request composition. *)
    pipeline : Handler.t -> Handler.t
  ; rev_routes : route list
  ; not_found : Handler.t option
  }

let wrap pipeline handler = pipeline (Handler.apply handler)

let build pipeline routes =
  List.fold_left
    (fun r route ->
       match
         Ax_router.Radix.add r route.method_ route.path (wrap pipeline route.endpoint)
       with
       | Ok r -> r
       | Error _ -> assert false (* routes were validated at registration *))
    (Ax_router.Radix.create ())
    routes
;;

let create () =
  (* [App.t] is fully immutable: route registration returns an updated
     persistent [Ax_router.Radix.t] snapshot, so worker domains can share it
     without locks. *)
  { routes = Ax_router.Radix.create ()
  ; pipeline = Fun.id
  ; rev_routes = []
  ; not_found = None
  }
;;

let use middleware t =
  let pipeline = fun h -> t.pipeline (middleware h) in
  { t with pipeline; routes = build pipeline (List.rev t.rev_routes) }
;;

let route m path handler t =
  let wrapped = wrap t.pipeline handler in
  match Ax_router.Radix.add t.routes m path wrapped with
  | Ok routes ->
    { t with
      routes
    ; rev_routes = { method_ = m; path; endpoint = handler } :: t.rev_routes
    }
  | Error msg -> invalid_arg msg
;;

let get path handler t = route Ax_types.Method.Get path handler t
let post path handler t = route Ax_types.Method.Post path handler t
let put path handler t = route Ax_types.Method.Put path handler t
let delete path handler t = route Ax_types.Method.Delete path handler t
let patch path handler t = route Ax_types.Method.Patch path handler t
let head path handler t = route Ax_types.Method.Head path handler t
let options path handler t = route Ax_types.Method.Options path handler t

let has_double_slash s =
  let rec go i =
    i + 1 < String.length s && ((s.[i] = '/' && s.[i + 1] = '/') || go (i + 1))
  in
  go 0
;;

let validate_prefix prefix =
  let len = String.length prefix in
  if
    len = 0
    || prefix.[0] <> '/'
    || (len > 1 && prefix.[len - 1] = '/')
    || has_double_slash prefix
  then invalid_arg ("App.scope: malformed prefix " ^ prefix)
;;

let join prefix path =
  let joined =
    if prefix = "/" then path else if path = "/" then prefix else prefix ^ path
  in
  assert (String.length joined > 0 && joined.[0] = '/');
  assert (not (has_double_slash joined));
  joined
;;

let scope prefix sub app =
  validate_prefix prefix;
  List.fold_left
    (fun acc sroute ->
       let path = join prefix sroute.path in
       let endpoint = wrap sub.pipeline sroute.endpoint in
       match
         Ax_router.Radix.add acc.routes sroute.method_ path (wrap acc.pipeline endpoint)
       with
       | Ok routes ->
         { acc with
           routes
         ; rev_routes = { sroute with path; endpoint } :: acc.rev_routes
         }
       | Error msg -> invalid_arg msg)
    app
    (List.rev sub.rev_routes)
;;

let merge other app = scope "/" other app
let not_found handler app = { app with not_found = Some handler }

let dispatch wrapped params req =
  let ctx = Context.create req params in
  try
    let resp = wrapped ctx in
    let code = Ax_types.Status.code (Ax_types.Response.status resp) in
    assert (code >= 100 && code <= 599);
    resp
  with
  | exn -> Error_handling.of_exception exn
;;

let not_found_response t req =
  match t.not_found with
  | Some handler -> dispatch (wrap t.pipeline handler) Ax_router.Params.empty req
  | None -> Error_handling.not_found ()
;;

let allow_methods methods =
  if List.mem Ax_types.Method.Get methods && not (List.mem Ax_types.Method.Head methods)
  then List.sort_uniq compare (Ax_types.Method.Head :: methods)
  else methods
;;

let head_response resp =
  let code = Ax_types.Status.to_int (Ax_types.Response.status resp) in
  let hdrs = Ax_types.Response.headers resp in
  let synthesize =
    (* Streams have unknown length: never call [Body.length] (returns 0)
       or synthesize [Content-Length: 0] for them. *)
    (not (Ax_types.Body.is_stream (Ax_types.Response.body resp)))
    && (not (Ax_types.Headers.mem hdrs "content-length"))
    && (not (Ax_types.Headers.mem hdrs "transfer-encoding"))
    && not ((code >= 100 && code < 200) || code = 204 || code = 304)
  in
  let hdrs =
    if synthesize
    then (
      match
        Ax_types.Headers.add
          "content-length"
          (string_of_int (Ax_types.Body.length (Ax_types.Response.body resp)))
          hdrs
      with
      | Ok h -> h
      | Error _ -> hdrs)
    else hdrs
  in
  Ax_types.Response.make
    ~version:(Ax_types.Response.version resp)
    (Ax_types.Response.status resp)
    hdrs
    Ax_types.Body.empty
;;

let handle t req =
  let method_ = Ax_types.Request.method_ req in
  let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
  match Ax_router.Radix.lookup t.routes method_ path with
  | Ax_router.Radix.Match (wrapped, params) -> dispatch wrapped params req
  | outcome ->
    let get_fallback =
      match method_ with
      | Ax_types.Method.Head ->
        (match Ax_router.Radix.lookup t.routes Ax_types.Method.Get path with
         | Ax_router.Radix.Match (wrapped, params) -> Some (wrapped, params)
         | _ -> None)
      | _ -> None
    in
    (match get_fallback with
     | Some (wrapped, params) -> head_response (dispatch wrapped params req)
     | None ->
       (match outcome with
        | Ax_router.Radix.No_match -> not_found_response t req
        | Ax_router.Radix.Method_not_allowed methods ->
          Error_handling.method_not_allowed (allow_methods methods)
        | Ax_router.Radix.Match _ -> assert false))
;;
