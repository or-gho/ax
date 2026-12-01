open Ax

let () =
  let app =
    App.create ()
    |> App.post "/echo" (fun ctx ->
        match Ax_extract.Body.raw ctx with
        | Ok s ->
          Response.text ~status:Status.accepted s
            |> Response.with_header "x-echo" "yes"
        | Error e -> Ax_extract.error_response e)
    |> App.get "/agent" (fun ctx ->
        let ua =
          match Ax_extract.Headers.string "user-agent" ctx with
          | Ok s -> s
          | Error _ -> "unknown"
        in
        let cl = Context.header ctx "content-length" in
        Response.text (Printf.sprintf "ua=%s content-length=%s"
                         ua (match cl with Some v -> v | None -> "none")))
  in
  let post_echo body =
    Request.post "/echo"
      ~headers:(Headers.of_list_exn
                  [ ("content-type", "text/plain")
                  ; ("x-custom", "abc")
                  ])
      ~body:(Body.of_bytes body)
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
  let resp2 =
    App.handle app
      (Request.get "/agent"
         ~headers:(Headers.of_list_exn [ ("user-agent", "example/1.0") ]))
  in
  let body2 =
    match Body.take (Response.body resp2) with Some s -> s | None -> "?"
  in
  Printf.printf "GET /agent -> %d %s\n"
    (Status.code (Response.status resp2)) body2;
  assert (Status.code (Response.status resp2) = 200)
