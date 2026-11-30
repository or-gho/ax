open Ax

let get path =
  Request.make Method.Get
    (Request.Target.make ~path ~query:"")
    Version.Http11 Headers.empty Body.empty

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
    |> fun a -> App.get a "/" (fun _ -> Response.text "Hello, world!")
  in
  let resp = App.handle app (get "/") in
  assert (Status.code (Response.status resp) = 200);
  show "GET /" resp
