open Ax

let headers fields =
  match Headers.of_list fields with
  | Ok h -> h
  | Error e -> failwith e

let () =
  let app =
    App.create ()
    |> fun a ->
    App.get a "/search" (fun ctx ->
        let open Extract in
        let ext =
          (let*) (Query.int "page") (fun page ->
              (let+) (Query.string_opt "q") (fun q ->
                  (page, q)))
        in
        match Extract.run ext ctx with
        | Ok (page, q) ->
          let q_str = match q with Some s -> s | None -> "" in
          Response.text
            (Printf.sprintf "page=%d q=%s" page q_str)
        | Error _ ->
          Response.text ~status:Status.bad_request "bad query")
    |> fun a ->
    App.get a "/prefs" (fun ctx ->
        let open Extract in
        let ext =
          (let*) (Cookies.get "session") (fun session ->
              (let+) (Headers.get_opt "x-theme") (fun theme ->
                  (session, theme)))
        in
        match Extract.run ext ctx with
        | Ok (session, theme) ->
          let theme_str = match theme with Some t -> t | None -> "light" in
          Response.text
            (Printf.sprintf "session=%s theme=%s" session theme_str)
            |> Response.with_header "set-cookie" "session=renewed; Path=/"
        | Error _ ->
          Response.text ~status:Status.unauthorized "missing session")
  in
  let req ?query ?hdrs path =
    let hdrs = match hdrs with Some h -> h | None -> Headers.empty in
    let query = match query with Some q -> q | None -> "" in
    Request.make Method.Get
      (Request.Target.make ~path ~query)
      Version.Http11 hdrs Body.empty
  in
  let show label resp =
    let body =
      match Body.take (Response.body resp) with Some s -> s | None -> "?"
    in
    Printf.printf "%-24s %d %s\n" label
      (Status.code (Response.status resp)) body
  in
  show "GET /search?page=2&q=ax"
    (App.handle app
       (req ~query:"page=2&q=ax" ~hdrs:Headers.empty "/search"));
  show "GET /search?page=abc (400)"
    (App.handle app (req ~query:"page=abc" ~hdrs:Headers.empty "/search"));
  show "GET /prefs (cookie+hdr)"
    (App.handle app
       (req ~hdrs:(headers
                     [ ("cookie", "session=abc123")
                     ; ("x-theme", "dark")
                     ])
          "/prefs"));
  show "GET /prefs (no cookie, 401)"
    (App.handle app (req ~hdrs:Headers.empty "/prefs"))
