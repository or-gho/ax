open Ax

let status resp = Status.code (Response.status resp)

let body_of resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"

let () =
  let app =
    App.create ()
    |> App.get "/users" (fun _ -> Response.text "user-list")
    |> App.get "/users/:id" (fun ctx ->
        let id =
          match Context.param ctx "id" with
          | Some s -> s
          | None -> "?"
        in
        Response.text ("user-" ^ id))
    |> App.post "/users" (fun _ ->
        Response.text ~status:Status.created "user-created")
    |> App.delete "/users/:id" (fun _ -> Response.text "user-deleted")
    |> App.get "/files/*" (fun _ -> Response.text "wildcard")
  in
  let check label req expect =
    let resp = App.handle app req in
    let got = status resp in
    Printf.printf "%-22s %d %s\n" label got (body_of resp);
    assert (got = expect)
  in
  check "GET /users" (Request.get "/users") 200;
  check "GET /users/42" (Request.get "/users/42") 200;
  check "POST /users" (Request.post "/users") 201;
  check "DELETE /users/42" (Request.delete "/users/42") 200;
  check "GET /files/a/b/c" (Request.get "/files/a/b/c") 200;
  check "GET /missing (404)" (Request.get "/missing") 404;
  check "PUT /users (405)" (Request.put "/users") 405
