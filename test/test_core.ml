open Core
open Ax_types

(* ---------- helpers ---------- *)

let mk_request m path =
  Request.make m
    (Request.Target.make path)
    Version.Http11 Headers.empty Body.empty

let empty_params =
  match Router.Params.of_list [] with
  | Ok p -> p
  | Error _ -> assert false

let opt = function Some s -> s | None -> "<none>"

let body_string resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"

let status_code resp = Status.code (Response.status resp)

(* ---------- snapshot tests ---------- *)

let%expect_test "dispatch with path params and typed context keys" =
  let app = App.create () in
  let user_key = Context.create_key "user" in
  let req_key = Context.create_key "req-id" in
  let app =
    App.get "/users/:id"
      (fun ctx ->
        let id = match Context.param ctx "id" with Some s -> s | None -> "?" in
        let ctx = Context.set ctx user_key ("u-" ^ id) in
        let ctx = Context.set ctx req_key "r-1" in
        let user = match Context.get ctx user_key with Some s -> s | None -> "?" in
        let rid = match Context.get ctx req_key with Some s -> s | None -> "?" in
        Response.make Status.ok Headers.empty
          (Body.of_bytes (Printf.sprintf "id=%s user=%s rid=%s" id user rid)))
      app
  in
  let resp = App.handle app (mk_request Method.Get "/users/42") in
  Printf.printf "status=%d body=%S\n" (status_code resp) (body_string resp);
  [%expect
    {|status=200 body="id=42 user=u-42 rid=r-1"
    |}]

let%expect_test "context key isolation and overwrite" =
  let k1 = Context.create_key "k" in
  let k2 = Context.create_key "k" in
  let ctx0 = Context.create (mk_request Method.Get "/") empty_params in
  let ctx1 = Context.set ctx0 k1 "first" in
  let ctx2 = Context.set ctx1 k1 "second" in
  let ctx3 = Context.set ctx2 k2 "other" in
  Printf.printf "k1=%S k2=%S ctx0_k1=%S\n"
    (opt (Context.get ctx3 k1)) (opt (Context.get ctx3 k2)) (opt (Context.get ctx0 k1));
  [%expect {|k1="second" k2="other" ctx0_k1="<none>"|}]

let%expect_test "middleware onion order" =
  let events = ref [] in
  let mw name (next : Handler.t) : Handler.t =
    fun ctx ->
      events := ("enter-" ^ name) :: !events;
      let resp = next ctx in
      events := ("exit-" ^ name) :: !events;
      resp
  in
  let composed = Middleware.chain [ mw "a"; mw "b"; mw "c" ] (fun _ -> Response.make Status.ok Headers.empty (Body.of_bytes "done")) in
  let ctx = Context.create (mk_request Method.Get "/") empty_params in
  let resp = composed ctx in
  Printf.printf "body=%S trace=%s\n" (body_string resp)
    (String.concat "," (List.rev !events));
  [%expect {|body="done" trace=enter-a,enter-b,enter-c,exit-c,exit-b,exit-a|}]

let%expect_test "404 and 405 responses" =
  let app = App.create () in
  let app = App.get "/only-get" (fun _ -> Response.make Status.ok Headers.empty Body.empty) app in
  let app = App.post "/only-get" (fun _ -> Response.make Status.ok Headers.empty Body.empty) app in
  let r404 = App.handle app (mk_request Method.Get "/missing") in
  let r405 = App.handle app (mk_request Method.Put "/only-get") in
  Printf.printf "404=%d 405=%d allow=%S\n" (status_code r404) (status_code r405)
    (opt (Headers.get (Response.headers r405) "allow"));
  [%expect {|404=404 405=405 allow="GET, POST"|}]

let%expect_test "uncaught handler exception becomes 500" =
  let app = App.create () in
  let app =
    App.get "/boom" (fun _ -> raise (Failure "handler exploded")) app
  in
  let resp = App.handle app (mk_request Method.Get "/boom") in
  Printf.printf "status=%d body=%S\n" (status_code resp) (body_string resp);
  [%expect {|status=500 body="500 Internal Server Error"|}]

let%expect_test "patch/head/options routes and request constructors" =
  let app =
    App.create ()
    |> App.patch "/p" (fun _ -> Response.text "patched")
    |> App.head "/h" (fun _ -> Response.text "headed")
    |> App.options "/o" (fun _ -> Response.text "opts")
  in
  let show label req =
    let resp = App.handle app req in
    Printf.printf "%s: %d %s\n" label (status_code resp) (body_string resp)
  in
  show "PATCH /p" (Request.patch "/p");
  show "HEAD /h" (Request.head "/h");
  show "OPTIONS /o" (Request.options "/o");
  show "GET /p (405)" (Request.get "/p");
  [%expect {|
    PATCH /p: 200 patched
    HEAD /h: 200 headed
    OPTIONS /o: 200 opts
    GET /p (405): 405 405 Method Not Allowed
    |}]

let%expect_test "create_key stamps unique across worker domains" =
  let per_worker = 50 in
  let groups =
    Io.Server.spawn_workers 4 (fun () ->
        List.init per_worker (fun i -> Context.create_key (string_of_int i)))
  in
  let keys = List.concat (Array.to_list groups) in
  let indexed = List.mapi (fun i k -> (i, k)) keys in
  let ctx =
    List.fold_left
      (fun c (i, k) -> Context.set c k i)
      (Context.create (mk_request Method.Get "/") empty_params)
      indexed
  in
  let all_ok =
    List.for_all (fun (i, k) -> Context.get ctx k = Some i) indexed
  in
  Printf.printf "keys=%d all_unique=%b\n" (List.length keys) all_ok;
  [%expect {|keys=200 all_unique=true|}]

(* ---------- QCheck generators ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int

let token_chars = "abcdefghijklmnopqrstuvwxyz0123456789-"
let gen_tc = QCheck.map (fun i -> token_chars.[i mod String.length token_chars]) gen_natural

let gen_segment =
  QCheck.map
    (fun (c, cs) -> String.make 1 c ^ String.concat "" (List.map (fun x -> String.make 1 x) cs))
    (QCheck.pair gen_tc (QCheck.list gen_tc))

let gen_path =
  QCheck.map
    (fun segs -> "/" ^ String.concat "/" segs)
    (QCheck.list gen_segment)

let gen_methods = [ Method.Get; Method.Post; Method.Put; Method.Delete; Method.Patch ]
let gen_method = QCheck.map (fun i -> List.nth gen_methods (i mod List.length gen_methods)) gen_natural

(* ---------- strong QCheck conjunctions ---------- *)

let%expect_test "total response invariant: handle never raises, status always valid" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"total response"
       (QCheck.pair gen_method gen_path)
       (fun (m, path) ->
         let app = App.create () in
         let app = App.get "/users/:id" (fun _ -> Response.make Status.ok Headers.empty Body.empty) app in
         let app = App.post "/submit" (fun _ -> Response.make Status.created Headers.empty Body.empty) app in
         let app = App.get "/boom" (fun _ -> raise Not_found) app in
         let resp = App.handle app (mk_request m path) in
         let code = status_code resp in
         code >= 100 && code <= 599));
  [%expect {| |}]

let%expect_test "onion ordering invariance" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"onion order"
       (QCheck.int_range 0 5)
       (fun n ->
         let events = ref [] in
         let mk i =
           fun (next : Handler.t) : Handler.t ->
             fun ctx ->
               events := ("enter-" ^ string_of_int i) :: !events;
               let resp = next ctx in
               events := ("exit-" ^ string_of_int i) :: !events;
               resp
         in
         let middlewares = List.init n mk in
         let handler : Handler.t = fun _ -> events := "handler" :: !events; Response.make Status.ok Headers.empty Body.empty in
         let composed = Middleware.chain middlewares handler in
         let ctx = Context.create (mk_request Method.Get "/") empty_params in
         ignore (composed ctx);
         let expected = ref [] in
         for i = 0 to n - 1 do expected := ("enter-" ^ string_of_int i) :: !expected done;
         expected := "handler" :: !expected;
         for i = n - 1 downto 0 do expected := ("exit-" ^ string_of_int i) :: !expected done;
         List.rev !events = List.rev !expected));
  [%expect {| |}]

let%expect_test "unmatched routes never invoke the handler" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"unmatched safety"
       (QCheck.pair (QCheck.int_range 0 1) (QCheck.int_range 0 1000))
       (fun (kind, n) ->
         let calls = ref 0 in
         let app = App.create () in
         let app =
           App.get "/r/:p"
             (fun _ -> incr calls; Response.make Status.ok Headers.empty Body.empty)
             app
         in
         let (m, path) =
           if kind mod 2 = 0 then
             (* unregistered path -> 404 *)
             (List.nth gen_methods (kind mod List.length gen_methods), "/x/" ^ string_of_int n)
           else
             (* registered path shape, wrong method -> 405 *)
             (List.nth [ Method.Post; Method.Put; Method.Delete; Method.Patch ] (kind mod 4),
              "/r/" ^ string_of_int n)
         in
         let resp = App.handle app (mk_request m path) in
         let code = status_code resp in
         !calls = 0 && (code = 404 || code = 405)));
  [%expect {| |}]
