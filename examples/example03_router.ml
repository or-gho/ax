open Ax

let headers fields =
  match Headers.of_list fields with
  | Ok h -> h
  | Error e -> failwith e

let request ?method_ ?path ?query ?hdrs ?body () =
  let method_ = match method_ with Some m -> m | None -> Method.Get in
  let path = match path with Some p -> p | None -> "/" in
  let query = match query with Some q -> q | None -> "" in
  let hdrs = match hdrs with Some h -> h | None -> Headers.empty in
  let body = match body with Some b -> Body.of_bytes b | None -> Body.empty in
  Request.make method_
    (Request.Target.make ~path ~query)
    Version.Http11 hdrs body

let status resp = Status.code (Response.status resp)

let body_of resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"

let () =
  let app =
    App.create ()
    |> fun a -> App.get a "/users" (fun _ -> Response.text "user-list")
    |> fun a ->
    App.get a "/users/:id" (fun ctx ->
        let id =
          match Context.param ctx "id" with
          | Some s -> s
          | None -> "?"
        in
        Response.text ("user-" ^ id))
    |> fun a ->
    App.post a "/users" (fun _ ->
        Response.text ~status:Status.created "user-created")
    |> fun a ->
    App.delete a "/users/:id" (fun _ -> Response.text "user-deleted")
    |> fun a ->
    App.get a "/files/*" (fun _ -> Response.text "wildcard")
  in
  let check label method_ path expect =
    let resp =
      App.handle app (request ~method_ ~path ())
    in
    let got = status resp in
    Printf.printf "%-22s %d %s\n" label got (body_of resp);
    assert (got = expect)
  in
  check "GET /users" Method.Get "/users" 200;
  check "GET /users/42" Method.Get "/users/42" 200;
  check "POST /users" Method.Post "/users" 201;
  check "DELETE /users/42" Method.Delete "/users/42" 200;
  check "GET /files/a/b/c" Method.Get "/files/a/b/c" 200;
  check "GET /missing (404)" Method.Get "/missing" 404;
  check "PUT /users (405)" Method.Put "/users" 405
