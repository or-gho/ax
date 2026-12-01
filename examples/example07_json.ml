open Ax

type user =
  { name : string
  ; age : int
  }

let decode_user = function
  | `Assoc fields ->
    (match List.assoc_opt "name" fields, List.assoc_opt "age" fields with
     | Some (`String name), Some (`Int age) when age >= 0 -> Ok { name; age }
     | Some (`String _), Some (`Int _) -> Error "age must be non-negative"
     | _ -> Error "expected {\"name\": string, \"age\": int}")
  | _ -> Error "expected a JSON object"
;;

let () =
  let create_user =
    Ax_extract.handle
      (let open Ax_extract in
       ( and+ ) (Ax_yojson.body decode_user) (Headers.string_opt "x-request-id"))
      (fun (u, rid) _ ->
         Ax_yojson.json
           ~status:Status.created
           (`Assoc
               [ "name", `String u.name
               ; "age", `Int u.age
               ; "adult", `Bool (u.age >= 18)
               ; ( "request_id"
                 , match rid with
                   | Some r -> `String r
                   | None -> `Null )
               ]))
  in
  let app = App.create () |> App.post "/users" create_user in
  let show label resp =
    let body =
      match Body.take (Response.body resp) with
      | Some s -> s
      | None -> "?"
    in
    Printf.printf "%-26s %d %s\n" label (Status.code (Response.status resp)) body
  in
  let post body =
    Request.post
      "/users"
      ~headers:(Headers.of_list_exn [ "content-type", "application/json" ])
      ~body:(Body.of_string body)
  in
  let post_with_rid body =
    Request.post
      "/users"
      ~headers:
        (Headers.of_list_exn
           [ "content-type", "application/json"; "x-request-id", "req-9" ])
      ~body:(Body.of_string body)
  in
  show
    "POST /users (valid)"
    (App.handle app (post_with_rid "{\"name\":\"ada\",\"age\":36}"));
  show "POST /users (bad json)" (App.handle app (post "{\"name\":\"ada\"}"));
  show "POST /users (wrong types)" (App.handle app (post "{\"name\":42,\"age\":\"x\"}"));
  show "POST /users (negative age)" (App.handle app (post "{\"name\":\"bo\",\"age\":-3}"))
;;
