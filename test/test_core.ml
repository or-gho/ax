open Ax_core
open Ax_types

(* ---------- helpers ---------- *)

let mk_request m path =
  Request.make
    m
    (Request.Target.make path ~query:"")
    Version.Http11
    Headers.empty
    Body.empty
;;

let empty_params =
  match Ax_router.Params.of_list [] with
  | Ok p -> p
  | Error _ -> assert false
;;

let opt = function
  | Some s -> s
  | None -> "<none>"
;;

let body_string resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"
;;

let status_code resp = Status.code (Response.status resp)

(* ---------- snapshot tests ---------- *)

let%expect_test "dispatch with path params and typed context keys" =
  let app = App.create () in
  let user_key = Context.create_key "user" in
  let req_key = Context.create_key "req-id" in
  let app =
    App.get
      "/users/:id"
      (fun ctx ->
         let id =
           match Context.param ctx "id" with
           | Some s -> s
           | None -> "?"
         in
         let ctx = Context.set ctx user_key ("u-" ^ id) in
         let ctx = Context.set ctx req_key "r-1" in
         let user =
           match Context.get ctx user_key with
           | Some s -> s
           | None -> "?"
         in
         let rid =
           match Context.get ctx req_key with
           | Some s -> s
           | None -> "?"
         in
         Response.make
           Status.ok
           Headers.empty
           (Body.of_string (Printf.sprintf "id=%s user=%s rid=%s" id user rid)))
      app
  in
  let resp = App.handle app (mk_request Method.Get "/users/42") in
  Printf.printf "status=%d body=%S\n" (status_code resp) (body_string resp);
  [%expect
    {|status=200 body="id=42 user=u-42 rid=r-1"
    |}]
;;

let%expect_test "context key isolation and overwrite" =
  let k1 = Context.create_key "k" in
  let k2 = Context.create_key "k" in
  let ctx0 = Context.create (mk_request Method.Get "/") empty_params in
  let ctx1 = Context.set ctx0 k1 "first" in
  let ctx2 = Context.set ctx1 k1 "second" in
  let ctx3 = Context.set ctx2 k2 "other" in
  Printf.printf
    "k1=%S k2=%S ctx0_k1=%S\n"
    (opt (Context.get ctx3 k1))
    (opt (Context.get ctx3 k2))
    (opt (Context.get ctx0 k1));
  [%expect {|k1="second" k2="other" ctx0_k1="<none>"|}]
;;

let%expect_test "context GADT keys isolate across types and updates" =
  let user_s : string Context.key = Context.create_key "user" in
  let user_i : int Context.key = Context.create_key "user" in
  let ctx0 = Context.create (mk_request Method.Get "/") empty_params in
  let ctx1 = Context.set ctx0 user_s "alice" in
  let ctx2 = Context.set ctx1 user_i 42 in
  let ctx3 = Context.set ctx2 user_s "bob" in
  let show_int = function
    | Some i -> string_of_int i
    | None -> "<none>"
  in
  Printf.printf
    "s=%S i=%s ctx1_s=%S ctx1_i=%s ctx0_s=%S names=%S/%S\n"
    (opt (Context.get ctx3 user_s))
    (show_int (Context.get ctx3 user_i))
    (opt (Context.get ctx1 user_s))
    (show_int (Context.get ctx1 user_i))
    (opt (Context.get ctx0 user_s))
    (Context.key_name user_s)
    (Context.key_name user_i);
  [%expect
    {| s="bob" i=42 ctx1_s="alice" ctx1_i=<none> ctx0_s="<none>" names="user"/"user" |}]
;;

let%expect_test "middleware onion order" =
  let events = ref [] in
  let mw name (next : Handler.t) : Handler.t =
    fun ctx ->
    events := ("enter-" ^ name) :: !events;
    let resp = next ctx in
    events := ("exit-" ^ name) :: !events;
    resp
  in
  let composed =
    Middleware.chain
      [ mw "a"; mw "b"; mw "c" ]
      (fun _ -> Response.make Status.ok Headers.empty (Body.of_string "done"))
  in
  let ctx = Context.create (mk_request Method.Get "/") empty_params in
  let resp = composed ctx in
  Printf.printf
    "body=%S trace=%s\n"
    (body_string resp)
    (String.concat "," (List.rev !events));
  [%expect {|body="done" trace=enter-a,enter-b,enter-c,exit-c,exit-b,exit-a|}]
;;

let%expect_test "404 and 405 responses" =
  let app = App.create () in
  let app =
    App.get "/only-get" (fun _ -> Response.make Status.ok Headers.empty Body.empty) app
  in
  let app =
    App.post "/only-get" (fun _ -> Response.make Status.ok Headers.empty Body.empty) app
  in
  let r404 = App.handle app (mk_request Method.Get "/missing") in
  let r405 = App.handle app (mk_request Method.Put "/only-get") in
  Printf.printf
    "404=%d 405=%d allow=%S\n"
    (status_code r404)
    (status_code r405)
    (opt (Headers.get (Response.headers r405) "allow"));
  [%expect {|404=404 405=405 allow="GET, POST, HEAD"|}]
;;

let%expect_test "uncaught handler exception becomes 500" =
  let app = App.create () in
  let app = App.get "/boom" (fun _ -> raise (Failure "handler exploded")) app in
  let resp = App.handle app (mk_request Method.Get "/boom") in
  Printf.printf "status=%d body=%S\n" (status_code resp) (body_string resp);
  [%expect {|status=500 body="500 Internal Server Error"|}]
;;

(* ---------- App.scope / merge / not_found / auto-HEAD ---------- *)

let%expect_test "nested App.scope middleware ordering and sibling isolation" =
  let events = ref [] in
  let mw name (next : Handler.t) : Handler.t =
    fun ctx ->
    events := ("enter-" ^ name) :: !events;
    let resp = next ctx in
    events := ("exit-" ^ name) :: !events;
    resp
  in
  let hit tag body =
    fun _ ->
    events := tag :: !events;
    Response.text body
  in
  let inner =
    App.create () |> App.use (mw "inner") |> App.get "/thing" (hit "handler" "thing")
  in
  let mid = App.create () |> App.use (mw "mid") |> App.scope "/v1" inner in
  let app =
    App.create ()
    |> App.use (mw "outer")
    |> App.get "/health" (hit "health" "ok")
    |> App.scope "/api" mid
  in
  let show label path =
    events := [];
    let resp = App.handle app (mk_request Method.Get path) in
    Printf.printf
      "%s: %d %s trace=%s\n"
      label
      (status_code resp)
      (body_string resp)
      (String.concat "," (List.rev !events))
  in
  show "scoped" "/api/v1/thing";
  show "health" "/health";
  [%expect
    {|
    scoped: 200 thing trace=enter-outer,enter-mid,enter-inner,handler,exit-inner,exit-mid,exit-outer
    health: 200 ok trace=enter-outer,health,exit-outer
    |}]
;;

let%expect_test "App.merge and App.not_found run through outer middleware" =
  let events = ref [] in
  let mw name (next : Handler.t) : Handler.t =
    fun ctx ->
    events := ("enter-" ^ name) :: !events;
    let resp = next ctx in
    events := ("exit-" ^ name) :: !events;
    resp
  in
  let sub =
    App.create ()
    |> App.use (mw "sub")
    |> App.get "/merged" (fun _ ->
      events := "sub-handler" :: !events;
      Response.text "merged")
  in
  let custom_404 _ =
    events := "nf" :: !events;
    Response.make Status.not_found Headers.empty (Body.of_string "custom-404")
  in
  let app =
    App.create () |> App.use (mw "outer") |> App.merge sub |> App.not_found custom_404
  in
  let show label path =
    events := [];
    let resp = App.handle app (mk_request Method.Get path) in
    Printf.printf
      "%s: %d %s trace=%s\n"
      label
      (status_code resp)
      (body_string resp)
      (String.concat "," (List.rev !events))
  in
  show "merged" "/merged";
  show "missing" "/nope";
  [%expect
    {|
    merged: 200 merged trace=enter-outer,enter-sub,sub-handler,exit-sub,exit-outer
    missing: 404 custom-404 trace=enter-outer,nf,exit-outer
    |}]
;;

let%expect_test "automatic HEAD fallback to GET" =
  let get_data _ = Response.text "hello" in
  let app = App.create () |> App.get "/data" get_data in
  let head_resp = App.handle app (mk_request Method.Head "/data") in
  let get_resp = App.handle app (mk_request Method.Get "/data") in
  Printf.printf
    "head: %d body=%S cl=%S ct=%S\n"
    (status_code head_resp)
    (body_string head_resp)
    (opt (Headers.get (Response.headers head_resp) "content-length"))
    (opt (Headers.get (Response.headers head_resp) "content-type"));
  Printf.printf "get:  %d body=%S\n" (status_code get_resp) (body_string get_resp);
  let app_h =
    App.create ()
    |> App.get "/h" (fun _ -> Response.text "get-body")
    |> App.head "/h" (fun _ -> Response.text "head-body")
  in
  let explicit = App.handle app_h (mk_request Method.Head "/h") in
  Printf.printf
    "explicit-head: %d body=%S\n"
    (status_code explicit)
    (body_string explicit);
  let put_resp = App.handle app (mk_request Method.Put "/data") in
  Printf.printf
    "put-allow: %d allow=%S\n"
    (status_code put_resp)
    (opt (Headers.get (Response.headers put_resp) "allow"));
  let app_post = App.create () |> App.post "/only" (fun _ -> Response.text "p") in
  let put_post = App.handle app_post (mk_request Method.Put "/only") in
  Printf.printf
    "post-only-allow: %d allow=%S\n"
    (status_code put_post)
    (opt (Headers.get (Response.headers put_post) "allow"));
  [%expect
    {|
    head: 200 body="" cl="5" ct="text/plain; charset=utf-8"
    get:  200 body="hello"
    explicit-head: 200 body="head-body"
    put-allow: 405 allow="GET, HEAD"
    post-only-allow: 405 allow="POST"
    |}]
;;

(* ---------- QCheck generators ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int
let token_chars = "abcdefghijklmnopqrstuvwxyz0123456789-"

let gen_tc =
  QCheck.map (fun i -> token_chars.[i mod String.length token_chars]) gen_natural
;;

let gen_segment =
  QCheck.map
    (fun (c, cs) ->
       String.make 1 c ^ String.concat "" (List.map (fun x -> String.make 1 x) cs))
    (QCheck.pair gen_tc (QCheck.list gen_tc))
;;

let gen_path =
  QCheck.map (fun segs -> "/" ^ String.concat "/" segs) (QCheck.list gen_segment)
;;

let gen_methods = [ Method.Get; Method.Post; Method.Put; Method.Delete; Method.Patch ]

let gen_method =
  QCheck.map (fun i -> List.nth gen_methods (i mod List.length gen_methods)) gen_natural
;;

(* ---------- strong QCheck conjunctions ---------- *)

let%expect_test "total response invariant: handle never raises, status always valid" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"total response"
       (QCheck.pair gen_method gen_path)
       (fun (m, path) ->
          let app = App.create () in
          let app =
            App.get
              "/users/:id"
              (fun _ -> Response.make Status.ok Headers.empty Body.empty)
              app
          in
          let app =
            App.post
              "/submit"
              (fun _ -> Response.make Status.created Headers.empty Body.empty)
              app
          in
          let app = App.get "/boom" (fun _ -> raise Not_found) app in
          let resp = App.handle app (mk_request m path) in
          let code = status_code resp in
          code >= 100 && code <= 599));
  [%expect {| |}]
;;

let%expect_test "onion ordering invariance" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"onion order" (QCheck.int_range 0 5) (fun n ->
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
       let handler : Handler.t =
         fun _ ->
         events := "handler" :: !events;
         Response.make Status.ok Headers.empty Body.empty
       in
       let composed = Middleware.chain middlewares handler in
       let ctx = Context.create (mk_request Method.Get "/") empty_params in
       ignore (composed ctx);
       let expected = ref [] in
       for i = 0 to n - 1 do
         expected := ("enter-" ^ string_of_int i) :: !expected
       done;
       expected := "handler" :: !expected;
       for i = n - 1 downto 0 do
         expected := ("exit-" ^ string_of_int i) :: !expected
       done;
       List.rev !events = List.rev !expected));
  [%expect {| |}]
;;

let%expect_test "unmatched routes never invoke the handler" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"unmatched safety"
       (QCheck.pair (QCheck.int_range 0 1) (QCheck.int_range 0 1000))
       (fun (kind, n) ->
          let calls = ref 0 in
          let app = App.create () in
          let app =
            App.get
              "/r/:p"
              (fun _ ->
                 incr calls;
                 Response.make Status.ok Headers.empty Body.empty)
              app
          in
          let m, path =
            if kind mod 2 = 0
            then
              (* unregistered path -> 404 *)
              ( List.nth gen_methods (kind mod List.length gen_methods)
              , "/x/" ^ string_of_int n )
            else
              (* registered path shape, wrong method -> 405 *)
              ( List.nth
                  [ Method.Post; Method.Put; Method.Delete; Method.Patch ]
                  (kind mod 4)
              , "/r/" ^ string_of_int n )
          in
          let resp = App.handle app (mk_request m path) in
          let code = status_code resp in
          !calls = 0 && (code = 404 || code = 405)));
  [%expect {| |}]
;;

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
  [%expect
    {|
    PATCH /p: 200 patched
    HEAD /h: 200 headed
    OPTIONS /o: 200 opts
    GET /p (405): 405 405 Method Not Allowed
    |}]
;;

let%expect_test "create_key stamps unique across worker domains" =
  let per_worker = 50 in
  let groups =
    Ax_io.Server.spawn_workers 4 (fun () ->
      List.init per_worker (fun i -> Context.create_key (string_of_int i)))
  in
  let keys = List.concat (Array.to_list groups) in
  let indexed = List.mapi (fun i k -> i, k) keys in
  let ctx =
    List.fold_left
      (fun c (i, k) -> Context.set c k i)
      (Context.create (mk_request Method.Get "/") empty_params)
      indexed
  in
  let all_ok = List.for_all (fun (i, k) -> Context.get ctx k = Some i) indexed in
  Printf.printf "keys=%d all_unique=%b\n" (List.length keys) all_ok;
  [%expect {|keys=200 all_unique=true|}]
;;

(* ---------- App precomposition oracle (audit N1/N2) ---------- *)

(* Middleware and handlers record their trace into [events]; the oracle
   below rebuilds the pre-refactor semantics — a per-request
   [Middleware.chain] fold over the raw route handler — and requires
   [App.handle] to produce identical status, body, and trace. *)

let oracle_events = ref []

let oracle_mw i (next : Handler.t) : Handler.t =
  fun ctx ->
  oracle_events := ("e" ^ string_of_int i) :: !oracle_events;
  let resp = next ctx in
  oracle_events := ("x" ^ string_of_int i) :: !oracle_events;
  resp
;;

let oracle_handler hid (_ctx : Context.t) : Response.t =
  oracle_events := ("h" ^ string_of_int hid) :: !oracle_events;
  Response.make Status.ok Headers.empty (Body.of_string ("h" ^ string_of_int hid))
;;

type oracle_op =
  | OUse of int
  | ORoute of Method.t * string * int

let oracle_pats = [ "/"; "/a"; "/b/:x"; "/c/*"; "/d/e/:y" ]

let oracle_paths =
  [| "/"
   ; "/a"
   ; "/b/1"
   ; "/b/x"
   ; "/c/p/q"
   ; "/c"
   ; "/d/e/9"
   ; "/d/e"
   ; "/nope"
   ; "/a/b"
   ; "/b/"
  |]
;;

let pick_from pool =
  QCheck.map (fun i -> List.nth pool (i mod List.length pool)) gen_natural
;;

let gen_op =
  QCheck.map
    (fun ((tag, m), (p, h)) ->
       if tag land 3 = 0 then OUse (tag land 7) else ORoute (m, p, h land 3))
    (QCheck.pair
       (QCheck.pair gen_natural gen_method)
       (QCheck.pair (pick_from oracle_pats) gen_natural))
;;

let gen_ops = QCheck.list_size (QCheck.Gen.int_range 0 10) gen_op

let gen_queries =
  QCheck.list_size
    (QCheck.Gen.int_range 0 15)
    (QCheck.pair
       gen_method
       (QCheck.map (fun i -> oracle_paths.(i mod Array.length oracle_paths)) gen_natural))
;;

let oracle_build ops =
  let seen = ref [] in
  let app = ref (App.create ()) in
  let mws = ref [] in
  let srouter = ref (Ax_router.Simple.create ()) in
  List.iter
    (fun op ->
       match op with
       | OUse i ->
         let mw = oracle_mw i in
         app := App.use mw !app;
         mws := mw :: !mws
       | ORoute (m, p, hid) ->
         if not (List.exists (fun (m2, p2) -> m2 = m && p2 = p) !seen)
         then (
           seen := (m, p) :: !seen;
           app := App.route m p (oracle_handler hid) !app;
           match Ax_router.Simple.add !srouter m p hid with
           | Ok r -> srouter := r
           | Error _ -> assert false))
    ops;
  !app, List.rev !mws, !srouter
;;

let oracle_ref_handle mws srouter req m path =
  match Ax_router.Simple.lookup srouter m path with
  | Ax_router.Simple.No_match -> Error_handling.not_found ()
  | Ax_router.Simple.Method_not_allowed ms -> Error_handling.method_not_allowed ms
  | Ax_router.Simple.Match (hid, params) ->
    let ctx = Context.create req params in
    let h = oracle_handler hid in
    (try Middleware.chain mws (Handler.apply h) ctx with
     | exn -> Error_handling.of_exception exn)
;;

let%expect_test "404 and 405 bypass the middleware pipeline (legacy parity)" =
  oracle_events := [];
  let mw (next : Handler.t) (ctx : Context.t) : Response.t =
    oracle_events := "mw" :: !oracle_events;
    next ctx
  in
  let app =
    App.create () |> App.use mw |> App.get "/only" (fun _ -> Response.text "ok")
  in
  ignore (App.handle app (mk_request Method.Get "/missing"));
  ignore (App.handle app (mk_request Method.Put "/only"));
  Printf.printf "events=%d\n" (List.length !oracle_events);
  [%expect {|events=0|}]
;;

let%expect_test "app precomposition equals naive chain oracle" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"app precomposition oracle"
       ~count:80
       (QCheck.pair gen_ops gen_queries)
       (fun (ops, queries) ->
          oracle_events := [];
          let app, mws, srouter = oracle_build ops in
          List.for_all
            (fun (m, path) ->
               let req = mk_request m path in
               oracle_events := [];
               let r1 = App.handle app req in
               let o1 = status_code r1, body_string r1 in
               let t1 = List.rev !oracle_events in
               oracle_events := [];
               let r2 = oracle_ref_handle mws srouter req m path in
               let o2 = status_code r2, body_string r2 in
               let t2 = List.rev !oracle_events in
               o1 = o2 && t1 = t2)
            queries));
  [%expect {||}]
;;

(* ---------- App.scope QCheck oracles ---------- *)

let scope_join prefix path =
  if prefix = "/" then path else if path = "/" then prefix else prefix ^ path
;;

let gen_scope_prefix =
  QCheck.map (fun s -> if s = "" then "/" else s) (pick_from [ ""; "/a"; "/a/b" ])
;;

let scope_route_cases = [| "/", "/"; "/items", "/items"; "/items/:id", "/items/42" |]
let pick_scope_route = QCheck.map (fun i -> scope_route_cases.(i mod 3)) gen_natural

let scope_handler ctx =
  let id =
    match Context.param ctx "id" with
    | Some s -> s
    | None -> "-"
  in
  Response.text ("id=" ^ id)
;;

let%expect_test "App.scope equivalence oracle" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"scope equivalence"
       ~count:60
       (QCheck.pair gen_scope_prefix pick_scope_route)
       (fun (prefix, (pat, conc)) ->
          let sub = App.get pat scope_handler (App.create ()) in
          let scoped = App.scope prefix sub (App.create ()) in
          let direct = App.get (scope_join prefix pat) scope_handler (App.create ()) in
          let req_path = scope_join prefix conc in
          let r1 = App.handle scoped (mk_request Method.Get req_path) in
          let r2 = App.handle direct (mk_request Method.Get req_path) in
          status_code r1 = status_code r2
          && Headers.to_debug_string (Response.headers r1)
             = Headers.to_debug_string (Response.headers r2)
          && body_string r1 = body_string r2));
  [%expect {||}]
;;

let bad_scope_prefixes = [| ""; "api"; "api/"; "/api/"; "a/b"; "//"; "/a//" |]

let gen_bad_scope_prefix =
  QCheck.map
    (fun i -> bad_scope_prefixes.(i mod Array.length bad_scope_prefixes))
    gen_natural
;;

let%expect_test "App.scope rejects malformed prefixes" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"bad scope prefix"
       ~count:40
       gen_bad_scope_prefix
       (fun prefix ->
          let app = App.get "/" (fun _ -> Response.text "x") (App.create ()) in
          match
            try
              ignore (App.scope prefix app (App.create ()));
              false
            with
            | Invalid_argument _ -> true
          with
          | true -> true
          | false -> false));
  [%expect {||}]
;;

(* ---------- minor_words hot-path snapshot ---------- *)

let%expect_test "minor_words hot path — App.handle" =
  let events = ref [] in
  let mw i (next : Handler.t) : Handler.t =
    fun ctx ->
    events := i :: !events;
    next ctx
  in
  let app =
    App.create ()
    |> App.use (mw 1)
    |> App.use (mw 2)
    |> App.get "/users/:id" (fun ctx ->
      let _ = Context.param ctx "id" in
      Response.json "{\"ok\":true}")
  in
  let req =
    Request.get "/users/42" ~query:"page=3" ~headers:(Headers.of_list_exn [ "host", "x" ])
  in
  for _ = 1 to 20 do
    ignore (App.handle app req)
  done;
  Gc.minor ();
  let w0 = (Gc.quick_stat ()).Gc.minor_words in
  for _ = 1 to 100 do
    ignore (App.handle app (Sys.opaque_identity req))
  done;
  Gc.minor ();
  let w1 = (Gc.quick_stat ()).Gc.minor_words in
  Printf.printf "minor_words_delta=%d\n" (int_of_float (w1 -. w0));
  [%expect {| minor_words_delta=13425 |}]
;;

let%expect_test "automatic HEAD on streaming GET route strips body, keeps headers" =
  let app =
    App.create ()
    |> App.get "/events" (fun _ -> Response.sse (List.to_seq [ Sse.event "tick" ]))
  in
  let head_resp = App.handle app (mk_request Method.Head "/events") in
  let get_resp = App.handle app (mk_request Method.Get "/events") in
  let hdrs = Response.headers head_resp in
  Printf.printf
    "head: %d ct=%s cc=%s cl=%s te=%s body=%S stream=%b\n"
    (status_code head_resp)
    (opt (Headers.get hdrs "content-type"))
    (opt (Headers.get hdrs "cache-control"))
    (opt (Headers.get hdrs "content-length"))
    (opt (Headers.get hdrs "transfer-encoding"))
    (body_string head_resp)
    (Body.is_stream (Response.body head_resp));
  Printf.printf
    "get:  %d stream=%b\n"
    (status_code get_resp)
    (Body.is_stream (Response.body get_resp));
  [%expect
    {|
    head: 200 ct=text/event-stream; charset=utf-8 cc=no-cache cl=<none> te=<none> body="" stream=false
    get:  200 stream=true
    |}]
;;
