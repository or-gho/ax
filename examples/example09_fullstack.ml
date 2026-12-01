(* example09_fullstack.ml — authenticated task board on core ax + ax-crypto.
   Run with [--test] for the in-memory Ax.Test self-check; otherwise serves
   on port 8080. *)

open Ax

let () = Mirage_crypto_rng_unix.use_default ()

(* ---------- demo state ---------- *)

let users = [ "ada", "s3cret"; "grace", "hunter2" ]

(* Immutable board snapshot in a single [Atomic.t]: updates go through a
   compare-and-set loop, so no [ref]/[Mutex] is needed even with several
   worker domains. Tasks are (id, title, uploaded-filename option). *)
type board =
  { next_id : int
  ; tasks : (int * string * string option) list
  }

let board_state = Atomic.make { next_id = 1; tasks = [] }

let update_board f =
  let rec loop () =
    let s = Atomic.get board_state in
    let s' = f s in
    if Atomic.compare_and_set board_state s s' then s' else loop ()
  in
  loop ()
;;

let session_secret =
  Ax_crypto.Signed_cookie.secret_of_string "example09-fullstack-session-secret-32bytes"
;;

let user_key : string Context.key = Context.create_key "example09_user"

let add_task_row title filename =
  let s' =
    update_board (fun s ->
      { next_id = s.next_id + 1; tasks = (s.next_id, title, filename) :: s.tasks })
  in
  s'.next_id - 1
;;

let escape_html s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '\'' -> Buffer.add_string b "&#39;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b
;;

let task_items () =
  let items = (Atomic.get board_state).tasks in
  String.concat
    ""
    (List.map
       (fun (id, title, filename) ->
          "<li><a href=\"/app/tasks/"
          ^ string_of_int id
          ^ "\">"
          ^ escape_html title
          ^ "</a>"
          ^ (match filename with
             | Some f -> " <small>(" ^ escape_html f ^ ")</small>"
             | None -> "")
          ^ "</li>")
       (List.rev items))
;;

let find_task id = List.find_opt (fun (i, _, _) -> i = id) (Atomic.get board_state).tasks

let page title body =
  "<!doctype html><title>"
  ^ escape_html title
  ^ "</title><h1>"
  ^ escape_html title
  ^ "</h1>"
  ^ body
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
    (page
       "login"
       ("<form method=post action=\"/login\">"
        ^ "<input name=username> <input name=password type=password> "
        ^ "<button>sign in</button></form>"))
;;

let login ctx =
  Extract.handle
    Extract.(
      let+ user = Form.string "username"
      and+ pass = Form.string "password" in
      user, pass)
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
          ^ escape_html user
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
    Extract.handle
      Extract.(Form.string "title")
      (fun title _ ->
         ignore (add_task_row title None);
         Response.redirect "/app")
      ctx
;;

let upload ctx =
  match require_user ctx with
  | Error resp -> resp
  | Ok _ ->
    Extract.handle
      Extract.Multipart.multipart
      (fun mp _ ->
         match Extract.Multipart.field "title" mp with
         | None -> Response.text ~status:Status.bad_request "missing title"
         | Some title ->
           let fname =
             match Extract.Multipart.file "avatar" mp with
             | Some f -> Some f.Extract.Multipart.filename
             | None -> None
           in
           ignore (add_task_row title fname);
           Response.redirect "/app")
      ctx
;;

let task_detail ctx =
  Extract.handle
    Extract.(
      let+ id = Params.int "id"
      and+ _edit = Query.string_opt "edit" in
      id)
    (fun id _ ->
       match require_user ctx with
       | Error resp -> resp
       | Ok user ->
         (match find_task id with
          | Some (_, title, fname) ->
            Response.html
              (page
                 "task"
                 ("<p>"
                  ^ escape_html title
                  ^ "</p>"
                  ^ (match fname with
                     | Some f -> "<p>file: " ^ escape_html f ^ "</p>"
                     | None -> "")
                  ^ "<p>for "
                  ^ escape_html user
                  ^ "</p>"))
          | None -> Response.text ~status:Status.not_found "no such task"))
    ctx
;;

let events ctx =
  match require_user ctx with
  | Error resp -> resp
  | Ok _ ->
    let items = (Atomic.get board_state).tasks in
    (* [Sse.event] splits multi-line data into consecutive [data:] fields and
       rejects CR/LF/NUL in [event]/[id], so titles cannot break the frame. *)
    Response.sse
      (List.to_seq
         (Sse.event ~event:"ready" "connected"
          :: List.map
               (fun (id, title, _) ->
                  Sse.event ~event:"task" ~id:(string_of_int id) title)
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
    |> App.post "/upload" upload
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

let test_login client =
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
  hdrs
;;

let test_upload client hdrs =
  (* multipart upload: field + file part through Extract.Multipart *)
  let boundary = "axbnd09" in
  let mp_body =
    "--"
    ^ boundary
    ^ "\r\n"
    ^ "Content-Disposition: form-data; name=\"title\"\r\n\r\n"
    ^ "spec sheet\r\n"
    ^ "--"
    ^ boundary
    ^ "\r\n"
    ^ "Content-Disposition: form-data; name=\"avatar\"; filename=\"spec.pdf\"\r\n"
    ^ "Content-Type: application/pdf\r\n\r\n"
    ^ "%PDF-1.4 fake\r\n"
    ^ "--"
    ^ boundary
    ^ "--\r\n"
  in
  let up =
    Ax.Test.send
      ~headers:
        [ "x-csrf-token", List.assoc "csrf_token" (Ax.Test.cookies client)
        ; "content-type", "multipart/form-data; boundary=" ^ boundary
        ]
      ~body:(Body.of_string mp_body)
      client
      Method.Post
      "/app/upload"
  in
  assert (status_of up = 302);
  let board = Ax.Test.get client "/app" in
  let html = Body.contents (Response.body board) in
  assert (find_sub html "spec sheet" >= 0);
  assert (find_sub html "spec.pdf" >= 0)
;;

let test_board client hdrs =
  let add =
    Ax.Test.post_form ~headers:hdrs client "/app/tasks" [ "title", "write docs" ]
  in
  assert (status_of add = 302);
  (* XSS: markup in a task title must be escaped in the rendered board. *)
  let xss =
    Ax.Test.post_form
      ~headers:hdrs
      client
      "/app/tasks"
      [ "title", "<script>alert(1)</script>" ]
  in
  assert (status_of xss = 302);
  let board_resp = Ax.Test.get client "/app" in
  assert (status_of board_resp = 200);
  let html = Body.contents (Response.body board_resp) in
  assert (find_sub html "write docs" >= 0);
  assert (find_sub html "&lt;script&gt;alert(1)&lt;/script&gt;" >= 0);
  assert (find_sub html "<script>alert(1)</script>" < 0);
  test_upload client hdrs;
  (* detail route exercises the [and+] extractor pair *)
  let detail = Ax.Test.get client "/app/tasks/1" in
  assert (status_of detail = 200);
  assert (find_sub (Body.contents (Response.body detail)) "write docs" >= 0)
;;

let test_events_and_logout client hdrs =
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
  assert (status_of after = 401)
;;

let test () =
  let client = Ax.Test.client app in
  let hdrs = test_login client in
  test_board client hdrs;
  test_events_and_logout client hdrs;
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
