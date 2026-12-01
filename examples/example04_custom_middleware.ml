open Ax

(* Custom middleware: counts requests atomically (safe across worker
   domains) and stamps an x-request-id response header. *)
let request_counter () =
  let seen = Atomic.make 0 in
  fun next ->
    fun ctx ->
    let n = Atomic.fetch_and_add seen 1 in
    Response.with_header "x-request-id" (string_of_int n) (next ctx)
;;

let () =
  let principal_key = Context.create_key "principal" in
  let auth =
    Auth.bearer ~key:principal_key ~verify:(fun token ->
      if token = "s3cret"
      then Ok "demo-user"
      else Error (Response.text ~status:Status.unauthorized "bad token"))
  in
  let profile ctx =
    match Context.get ctx principal_key with
    | Some user -> Response.text ("hello " ^ user)
    | None -> Response.text ~status:Status.unauthorized "no principal"
  in
  let app =
    App.create ()
    |> App.use (request_counter ())
    |> App.use auth
    |> App.get "/profile" profile
  in
  let req_with_auth auth_hdr =
    match auth_hdr with
    | Some v ->
      Request.get "/profile" ~headers:(Headers.of_list_exn [ "authorization", v ])
    | None -> Request.get "/profile"
  in
  let resp1 = App.handle app (req_with_auth (Some "Bearer s3cret")) in
  let body1 =
    match Body.take (Response.body resp1) with
    | Some s -> s
    | None -> "?"
  in
  Printf.printf
    "auth ok: %d %s x-request-id=%s\n"
    (Status.code (Response.status resp1))
    body1
    (match Headers.get (Response.headers resp1) "x-request-id" with
     | Some v -> v
     | None -> "<absent>");
  assert (Status.code (Response.status resp1) = 200);
  let resp2 = App.handle app (req_with_auth None) in
  assert (Status.code (Response.status resp2) = 401);
  Printf.printf "no auth: %d\n" (Status.code (Response.status resp2))
;;
