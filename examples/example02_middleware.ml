open Ax

let get path =
  Request.make Method.Get
    (Request.Target.make ~path ~query:"")
    Version.Http11 Headers.empty Body.empty

let header resp name =
  match Headers.get (Response.headers resp) name with
  | Some v -> v
  | None -> "<absent>"

let () =
  let app =
    App.create ()
    |> fun a -> App.use a (Logger.make ~sink:(fun _ -> ()) ())
    |> fun a -> App.use a (Cors.make ())
    |> fun a -> App.get a "/data" (fun _ -> Response.text "payload")
  in
  let resp = App.handle app (get "/data") in
  Printf.printf "status=%d body-check=%s\n"
    (Status.code (Response.status resp))
    (match Body.take (Response.body resp) with Some s -> s | None -> "<taken>");
  Printf.printf "access-control-allow-origin=%s\n"
    (header resp "access-control-allow-origin");
  assert (Status.code (Response.status resp) = 200)
