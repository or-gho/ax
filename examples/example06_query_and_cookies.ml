open Ax

let () =
  let app =
    App.create ()
    |> App.get "/search" (fun ctx ->
        let open Ax_extract in
        let ext =
          (let*) (Query.int "page") (fun page ->
              (let+) (Query.string_opt "q") (fun q ->
                  (page, q)))
        in
        match Ax_extract.run ext ctx with
        | Ok (page, q) ->
          let q_str = match q with Some s -> s | None -> "" in
          Response.text
            (Printf.sprintf "page=%d q=%s" page q_str)
        | Error e -> Ax_extract.error_response e)
    |> App.get "/prefs" (fun ctx ->
        let open Ax_extract in
        let ext =
          (let*) (Cookies.string "session") (fun session ->
              (let+) (Headers.string_opt "x-theme") (fun theme ->
                  (session, theme)))
        in
        match Ax_extract.run ext ctx with
        | Ok (session, theme) ->
          let theme_str = match theme with Some t -> t | None -> "light" in
          Response.text
            (Printf.sprintf "session=%s theme=%s" session theme_str)
            |> Response.with_header "set-cookie" "session=renewed; Path=/"
        | Error _ ->
          Response.text ~status:Status.unauthorized "missing session")
  in
  let show label resp =
    let body =
      match Body.take (Response.body resp) with Some s -> s | None -> "?"
    in
    Printf.printf "%-24s %d %s\n" label
      (Status.code (Response.status resp)) body
  in
  show "GET /search?page=2&q=ax"
    (App.handle app (Request.get "/search" ~query:"page=2&q=ax"));
  show "GET /search?page=abc (400)"
    (App.handle app (Request.get "/search" ~query:"page=abc"));
  show "GET /prefs (cookie+hdr)"
    (App.handle app
       (Request.get "/prefs"
          ~headers:(Headers.of_list_exn
                      [ ("cookie", "session=abc123")
                      ; ("x-theme", "dark")
                      ])));
  show "GET /prefs (no cookie, 401)"
    (App.handle app (Request.get "/prefs"))
