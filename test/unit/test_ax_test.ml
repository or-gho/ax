open Ax_core
open Ax_types

(* ---------- Ax.Test in-memory client ---------- *)

let body_string resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"
;;

let status_code resp = Status.code (Response.status resp)

let demo_app () =
  let app = App.create () in
  let app =
    App.get
      "/items"
      (fun ctx ->
         match Ax_extract.Query.int_opt "page" ctx with
         | Ok (Some p) -> Response.text (string_of_int p)
         | _ -> Response.text "no-page")
      app
  in
  let app =
    App.post
      "/login"
      (fun _ctx ->
         Response.text "welcome"
         |> Response.with_cookie (Cookie.make_exn "session" "tok123"))
      app
  in
  let app =
    App.get
      "/whoami"
      (fun ctx ->
         match Ax_extract.Cookies.string "session" ctx with
         | Ok v -> Response.text ("session=" ^ v)
         | Error _ -> Response.make Status.unauthorized Headers.empty Body.empty)
      app
  in
  let app =
    App.post
      "/logout"
      (fun _ctx -> Response.clear_cookie "session" (Response.text "bye"))
      app
  in
  app
;;

let%expect_test "Ax.Test: query split, cookie jar login/logout" =
  let app = demo_app () in
  let c = Ax.Test.client app in
  let r1 = Ax.Test.get c "/items?page=2" in
  Printf.printf "query: %d %S\n" (status_code r1) (body_string r1);
  let r2 = Ax.Test.post_form c "/login" [ "user", "ada"; "pass", "x y" ] in
  Printf.printf
    "login: %d %S cookies=%S\n"
    (status_code r2)
    (body_string r2)
    (String.concat "," (List.map fst (Ax.Test.cookies c)));
  let r3 = Ax.Test.get c "/whoami" in
  Printf.printf "whoami: %d %S\n" (status_code r3) (body_string r3);
  let r4 = Ax.Test.post_json c "/login" "{\"u\":1}" in
  Printf.printf
    "post_json: %d cookies=%d\n"
    (status_code r4)
    (List.length (Ax.Test.cookies c));
  let r5 = Ax.Test.request app Ax_types.Method.Get "/whoami" in
  Printf.printf "stateless whoami: %d\n" (status_code r5);
  let r6 = Ax.Test.send c Ax_types.Method.Post "/logout" in
  Printf.printf
    "logout: %d cookies=%d\n"
    (status_code r6)
    (List.length (Ax.Test.cookies c));
  let r7 = Ax.Test.get c "/whoami" in
  Printf.printf "whoami-after-logout: %d\n" (status_code r7);
  Ax.Test.clear_cookies c;
  Printf.printf "cleared=%d\n" (List.length (Ax.Test.cookies c));
  [%expect
    {|
    query: 200 "2"
    login: 200 "welcome" cookies="session"
    whoami: 200 "session=tok123"
    post_json: 200 cookies=1
    stateless whoami: 401
    logout: 200 cookies=0
    whoami-after-logout: 401
    cleared=0
    |}]
;;
