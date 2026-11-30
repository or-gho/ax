open Ax

let show label resp =
  let body =
    match Body.take (Response.body resp) with
    | Some s -> s
    | None -> "<taken>"
  in
  Printf.printf "%-14s %d %s\n" label
    (Status.code (Response.status resp)) body

let () =
  let app =
    App.create ()
    |> App.get "/" (fun _ -> Response.text "Hello, world!")
  in
  let resp = App.handle app (Request.get "/") in
  assert (Status.code (Response.status resp) = 200);
  show "GET /" resp
