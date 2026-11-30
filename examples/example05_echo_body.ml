open Ax

let () =
  let app =
    App.create ()
    |> fun a ->
    App.post a "/echo" (fun ctx ->
        match Extract.Body.raw ctx with
        | Ok s ->
          Response.text ~status:Status.accepted s
            |> Response.with_header "x-echo" "yes"
        | Error _ ->
          Response.text ~status:Status.bad_request "unreadable body")
    |> fun a ->
    App.get a "/agent" (fun ctx ->
        let ua =
          match Extract.Headers.get "user-agent" ctx with
          | Ok s -> s
          | Error _ -> "unknown"
        in
        let cl = Context.header ctx "content-length" in
        Response.text (Printf.sprintf "ua=%s content-length=%s"
                         ua (match cl with Some v -> v | None -> "none")))
  in
  let post_echo body =
    let hdrs =
      match
        Headers.of_list
          [ ("content-type", "text/plain")
          ; ("x-custom", "abc")
          ]
      with
      | Ok h -> h
      | Error e -> failwith e
    in
    Request.make Method.Post
      (Request.Target.make ~path:"/echo" ~query:"")
      Version.Http11 hdrs (Body.of_bytes body)
  in
  let resp = App.handle app (post_echo "hello ax") in
  let body =
    match Body.take (Response.body resp) with Some s -> s | None -> "?"
  in
  Printf.printf "POST /echo -> %d body=%S x-echo=%s\n"
    (Status.code (Response.status resp)) body
    (match Headers.get (Response.headers resp) "x-echo" with
     | Some v -> v
     | None -> "<absent>");
  assert (Status.code (Response.status resp) = 202);
  let req =
    Request.make Method.Get
      (Request.Target.make ~path:"/agent" ~query:"")
      Version.Http11
      (match Headers.of_list [ ("user-agent", "example/1.0") ] with
       | Ok h -> h
       | Error e -> failwith e)
      Body.empty
  in
  let resp2 = App.handle app req in
  let body2 =
    match Body.take (Response.body resp2) with Some s -> s | None -> "?"
  in
  Printf.printf "GET /agent -> %d %s\n"
    (Status.code (Response.status resp2)) body2;
  assert (Status.code (Response.status resp2) = 200)
