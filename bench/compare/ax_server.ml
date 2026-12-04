(* Minimal TechEmpower-style ax server for cross-framework benchmarking.
   Built outside dune via ocamlfind (see run_compare.sh); kept in
   bench/compare so the main build never sees it. *)

open Ax

let port () =
  try int_of_string (Sys.getenv "PORT") with
  | Not_found -> 8080
  | Failure _ -> 8080

let host () =
  try Sys.getenv "HOST" with Not_found -> "127.0.0.1"

let app () =
  App.create ()
  |> App.get "/plaintext" (fun _ -> Response.text "Hello, World!")
  |> App.get "/json" (fun _ ->
       Ax_yojson.json
         (`Assoc
           [ ("message", `String "Hello, World!")
           ; ("id", `Int 42)
           ; ("ok", `Bool true) ]))
  |> App.get "/users/:id" (fun ctx ->
       let id =
         match Ax_extract.Params.string "id" ctx with
         | Ok s -> s
         | Error _ -> "0"
       in
       Ax_yojson.json
         (`Assoc
           [ ("id", `Int (try int_of_string id with _ -> 0))
           ; ("name", `String ("user-" ^ id))
           ; ("ok", `Bool true) ]))

let () =
  let config =
    { Config.default with host = host (); port = port (); workers = 4 }
  in
  match Server.run ~config (app ()) with
  | Ok () -> ()
  | Error e ->
    Printf.eprintf "ax_server: %s\n" e;
    exit 1
