open Ax

type user = { name : string; age : int }

let decode_user json =
  match
    (try Ok (Yojson.Safe.from_string json)
     with _ -> Error "malformed JSON text")
  with
  | Error e -> Error e
  | Ok (`Assoc fields) ->
    (match List.assoc_opt "name" fields, List.assoc_opt "age" fields with
     | Some (`String name), Some (`Int age) when age >= 0 ->
       Ok { name; age }
     | Some (`String _), Some (`Int _) -> Error "age must be non-negative"
     | _ -> Error "expected {\"name\": string, \"age\": int}")
  | Ok _ -> Error "expected a JSON object"

let json_headers =
  Headers.of_list_exn [ ("content-type", "application/json") ]

let () =
  let create_user ctx =
    let open Ax_extract in
    let ext =
      (let*) (Json.json decode_user) (fun u ->
          (let+) (Headers.string_opt "x-request-id") (fun rid ->
              `Assoc
                [ ("name", `String u.name)
                ; ("age", `Int u.age)
                ; ("adult", `Bool (u.age >= 18))
                ; ("request_id",
                   (match rid with Some r -> `String r | None -> `Null))
                ]))
    in
    match Ax_extract.run ext ctx with
    | Ok json ->
      Response.json ~status:Status.created
        (Yojson.Safe.to_string json)
    | Error e -> Ax_extract.error_response e
  in
  let app = App.create () |> App.post "/users" create_user in
  let show label resp =
    let body =
      match Body.take (Response.body resp) with Some s -> s | None -> "?"
    in
    Printf.printf "%-26s %d %s\n" label
      (Status.code (Response.status resp)) body
  in
  let post body =
    Request.post "/users" ~headers:json_headers ~body:(Body.of_bytes body)
  in
  let post_with_rid body =
    Request.post "/users"
      ~headers:(Headers.of_list_exn
                  [ ("content-type", "application/json")
                  ; ("x-request-id", "req-9")
                  ])
      ~body:(Body.of_bytes body)
  in
  show "POST /users (valid)"
    (App.handle app (post_with_rid "{\"name\":\"ada\",\"age\":36}"));
  show "POST /users (bad json)"
    (App.handle app (post "{\"name\":\"ada\"}"));
  show "POST /users (wrong types)"
    (App.handle app (post "{\"name\":42,\"age\":\"x\"}"));
  show "POST /users (negative age)"
    (App.handle app (post "{\"name\":\"bo\",\"age\":-3}"))
