(* example09_fullstack.ml — authenticated task board on core ax + ax-crypto.
   Run with [--test] for the in-memory Ax.Test self-check; otherwise serves
   on port 8080. *)

open Ax

let () = Mirage_crypto_rng_unix.use_default ()

(* ---------- demo state ---------- *)

let users = [ "ada", "s3cret"; "grace", "hunter2" ]
let tasks_data = ref ([] : (int * string) list)
let tasks_m = Mutex.create ()
let next_task = Atomic.make 1

let session_secret =
  Ax_crypto.Signed_cookie.secret_of_string "example09-fullstack-session-secret-32bytes"
;;

let user_key : string Context.key = Context.create_key "example09_user"

let add_task_row title =
  Mutex.lock tasks_m;
  let id = Atomic.fetch_and_add next_task 1 in
  tasks_data := (id, title) :: !tasks_data;
  Mutex.unlock tasks_m;
  id
;;

let task_items () =
  Mutex.lock tasks_m;
  let items = !tasks_data in
  Mutex.unlock tasks_m;
  String.concat
    ""
    (List.map
       (fun (id, title) ->
          "<li><a href=\"/app/tasks/" ^ string_of_int id ^ "\">" ^ title ^ "</a></li>")
       (List.rev items))
;;

let find_task id =
  Mutex.lock tasks_m;
  let r = List.assoc_opt id !tasks_data in
  Mutex.unlock tasks_m;
  r
;;

let page title body =
  "<!doctype html><title>" ^ title ^ "</title><h1>" ^ title ^ "</h1>" ^ body
;;

(* ---------- auth ---------- *)

(* Stashes the session user under a GADT [Context.key] for handlers. *)
let with_user : Middleware.t =
  fun next ctx ->
  let s = Ax_crypto.Session.load ~secret:session_secret ctx in
  match Ax_crypto.Session.get "user" s with
  | Some u -> next (Context.set ctx user_key u)
  | None -> next ctx
;;

let require_user ctx =
  match Context.get ctx user_key with
  | Some u -> Ok u
  | None -> Error (Response.text ~status:Status.unauthorized "login required")
;;

(* ---------- routes ---------- *)

let login_form =
  Response.html
    (page "login" "<form method=post action=\"/login\">"
     ^ "<input name=username> <input name=password type=password> "
     ^ "<button>sign in</button></form>")
;;

let login ctx =
  let open Extract in
  Extract.handle
    (( let* ) (Form.string "username") (fun user ->
       ( let+ ) (Form.string "password") (fun pass -> user, pass)))
    (fun (user, pass) _ ->
       match List.assoc_opt user users with
       | Some p when p = pass ->
         let s =
           Ax_crypto.Session.load ~secret:session_secret ctx
           |> Ax_crypto.Session.set "user" user
         in
         Response.redirect "/app" |> Ax_crypto.Session.commit ~secret:session_secret s
       | _ -> Response.text ~status:Status.unauthorized "bad credentials")
    ctx
;;

let board ctx =
  match require_user ctx with
  | Error resp -> resp
  | Ok user ->
    Response.html
      (page
         "tasks"
         ("<p>hello "
          ^ user
          ^ "</p><ul>"
          ^ task_items ()
          ^ "</ul><form method=post action=\"/app/tasks\">"
          ^ "<input name=title placeholder=\"new task\"> "
          ^ "<button>add</button></form>"))
;;

let add_task ctx =
  match require_user ctx with
  | Error resp -> resp
  | Ok _ ->
    let open Extract in
    Extract.handle
      (Form.string "title")
      (fun title _ ->
         ignore (add_task_row title);
         Response.redirect "/app")
      ctx
;;

let task_detail ctx =
  let open Extract in
  Extract.handle
    (( and+ ) (Params.int "id") (Query.string_opt "edit"))
    (fun (id, _) _ ->
       match require_user ctx with
       | Error resp -> resp
       | Ok user ->
         (match find_task id with
          | Some title ->
            Response.html (page "task" ("<p>" ^ title ^ "</p><p>for " ^ user ^ "</p>"))
          | None -> Response.text ~status:Status.not_found "no such task"))
    ctx
;;

let events ctx =
  match require_user ctx with
  | Error resp -> resp
  | Ok _ ->
    Mutex.lock tasks_m;
    let items = !tasks_data in
    Mutex.unlock tasks_m;
    Response.sse
      (List.to_seq
         (Sse.event ~event:"ready" "connected"
          :: List.map
               (fun (id, title) -> Sse.event ~event:"task" ~id:(string_of_int id) title)
               (List.rev items)))
;;

let logout _ctx = Response.text "bye" |> Ax_crypto.Session.clear

let app =
  let api =
    App.create ()
    |> App.get "/" board
    |> App.get "/tasks/:id" task_detail
    |> App.get "/events" events
    |> App.post "/tasks" add_task
  in
  App.create ()
  |> App.use Recover.default
  |> App.use Request_id.default
  |> App.use Security_headers.default
  |> App.use (Logger.make ~sink:(fun _ -> ()) ())
  |> App.use (Ax_crypto.Csrf.make ())
  |> App.use with_user
  |> App.get "/login" (fun _ -> login_form)
  |> App.post "/login" login
  |> App.post "/logout" logout
  |> App.scope "/app" api
  |> App.not_found (fun _ -> Response.text ~status:Status.not_found "not found")
;;

(* ---------- self-test ---------- *)

let find_sub s sub =
  let n = String.length s
  and m = String.length sub in
  let rec go i =
    if i + m > n then -1 else if String.sub s i m = sub then i else go (i + 1)
  in
  go 0
;;

let status_of resp = Status.code (Response.status resp)

let test () =
  let client = Ax.Test.client app in
  let login_get = Ax.Test.get client "/login" in
  assert (status_of login_get = 200);
  let csrf = List.assoc "csrf_token" (Ax.Test.cookies client) in
  let hdrs = [ "x-csrf-token", csrf ] in
  let login_resp =
    Ax.Test.post_form
      ~headers:hdrs
      client
      "/login"
      [ "username", "ada"; "password", "s3cret" ]
  in
  assert (status_of login_resp = 302);
  assert (List.mem_assoc "ax_session" (Ax.Test.cookies client));
  let add =
    Ax.Test.post_form ~headers:hdrs client "/app/tasks" [ "title", "write docs" ]
  in
  assert (status_of add = 302);
  let board_resp = Ax.Test.get client "/app" in
  assert (status_of board_resp = 200);
  assert (find_sub (Body.contents (Response.body board_resp)) "write docs" >= 0);
  let ev = Ax.Test.get client "/app/events" in
  assert (status_of ev = 200);
  let ct = Headers.get (Response.headers ev) "content-type" in
  assert (
    match ct with
    | Some v -> find_sub v "text/event-stream" >= 0
    | None -> false);
  let out = Ax.Test.post_form ~headers:hdrs client "/logout" [] in
  assert (status_of out = 200);
  let after = Ax.Test.get client "/app" in
  assert (status_of after = 401);
  print_endline "example09 --test: all assertions passed"
;;

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--test"
  then test ()
  else (
    match Server.run ~config:{ Config.default with port = 8080 } app with
    | Ok () -> ()
    | Error msg ->
      prerr_endline msg;
      exit 1)
;;
