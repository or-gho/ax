open Tyxml.Html

let page =
  let head =
    head
      (title (txt "My-app"))
      [ meta ~a:[ a_charset "UTF-8" ] ()
      ; meta
          ~a:[ a_name "viewport"; a_content "width=device-width, initial-scale=1.0" ]
          ()
      ; link ~rel:[ `Stylesheet ] ~href:"/app.css" ()
      ]
  in
  let body =
    body
      [ div ~a:[ a_id "app" ] []
      ; script ~a:[ a_src "/frontend/src/main.js" ] (txt "")
      ; script (txt "Elm.Main.init({\n  node: document.getElementById('app')\n});")
      ]
  in
  html head body
;;

let () =
  Dream.run
  @@ Dream.logger
  @@ Dream.router
       [ Dream.get "/" (fun _ -> Dream.html (Format.asprintf "%a" (pp ()) page))
       ; Dream.get "/app.css" (Dream.static "public")
       ; Dream.get "/**" (Dream.static "_build/default")
       ]
;;
