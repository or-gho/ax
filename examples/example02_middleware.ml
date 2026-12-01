open Ax

let header resp name =
  match Headers.get (Response.headers resp) name with
  | Some v -> v
  | None -> "<absent>"
;;

let () =
  let app =
    App.create ()
    |> App.use (Logger.make ~sink:(fun _ -> ()) ())
    |> App.use (Cors.make ())
    |> App.get "/data" (fun _ -> Response.text "payload")
  in
  let resp = App.handle app (Request.get "/data") in
  Printf.printf
    "status=%d body-check=%s\n"
    (Status.code (Response.status resp))
    (match Body.take (Response.body resp) with
     | Some s -> s
     | None -> "<taken>");
  Printf.printf
    "access-control-allow-origin=%s\n"
    (header resp "access-control-allow-origin");
  assert (Status.code (Response.status resp) = 200)
;;
