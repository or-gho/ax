open Ax_types
module RPC = Ax_rpc

(* ---------- helpers ---------- *)

let headers l =
  match Headers.of_list l with
  | Ok h -> h
  | Error e -> failwith e
;;

let empty_params = Ax_router.Params.empty

let mk_ctx m path query req_headers body rp =
  let req =
    Request.make m (Request.Target.make path ~query) Version.Http11 req_headers body
  in
  Ax_core.Context.create req rp
;;

let status_code resp = Status.code (Response.status resp)

let resp_body resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"
;;

let rh resp name = Headers.get (Response.headers resp) name

let opt = function
  | Some s -> s
  | None -> "<none>"
;;

(* ---------- fixtures ---------- *)

let ping = RPC.query "ping" ~input:RPC.unit ~output:RPC.string (fun _ () -> Ok "pong")
let double = RPC.query "double" ~input:RPC.int ~output:RPC.int (fun _ n -> Ok (n + n))

let greet =
  RPC.query "greet" ~input:RPC.string ~output:RPC.string (fun _ name -> Ok ("hi " ^ name))
;;

let add1 = RPC.mutation "add1" ~input:RPC.int ~output:RPC.int (fun _ n -> Ok (n + 1))
let echo = RPC.mutation "echo" ~input:RPC.string ~output:RPC.string (fun _ s -> Ok s)

let failp name code msg =
  RPC.query name ~input:RPC.unit ~output:RPC.string (fun _ () ->
    Error { RPC.code; message = msg })
;;

let whoami =
  RPC.query "whoami" ~input:RPC.unit ~output:RPC.string (fun ctx () ->
    Ok
      (match Ax_core.Context.header ctx "x-user" with
       | Some u -> "user:" ^ u
       | None -> "anon"))
;;

let router =
  RPC.empty
  |> RPC.add ping
  |> RPC.add double
  |> RPC.add greet
  |> RPC.add add1
  |> RPC.add echo
  |> RPC.add whoami
  |> RPC.add (failp "fail400" `Bad_request "bad input")
  |> RPC.add (failp "fail401" `Unauthorized "no auth")
  |> RPC.add (failp "fail403" `Forbidden "denied")
  |> RPC.add (failp "fail404" `Not_found "missing")
  |> RPC.add (failp "fail500" `Internal "boom")
;;

let app = RPC.mount router (Ax.App.create ())
let get path = Ax.Test.request app Method.Get path
let post path body = Ax.Test.request ~body:(Body.of_string body) app Method.Post path

let show tag resp =
  Printf.printf
    "%s status=%d ct=%s body=%S allow=%s\n"
    tag
    (status_code resp)
    (opt (rh resp "content-type"))
    (resp_body resp)
    (opt (rh resp "allow"))
;;

(* ---------- snapshot tests ---------- *)

let%expect_test "query unit input needs no query string" =
  show "ping" (get "/rpc/ping");
  show "ping-null" (get "/rpc/ping?input=null");
  [%expect
    {|
    ping status=200 ct=application/json; charset=utf-8 body="pong" allow=<none>
    ping-null status=200 ct=application/json; charset=utf-8 body="pong" allow=<none>
    |}]
;;

let%expect_test "query int and string inputs via ?input=" =
  show "double" (get "/rpc/double?input=21");
  show "greet" (get "/rpc/greet?input=world");
  show "greet-encoded" (get "/rpc/greet?input=hello%20there");
  show "double-missing" (get "/rpc/double");
  show "double-bad" (get "/rpc/double?input=abc");
  [%expect
    {|
    double status=200 ct=application/json; charset=utf-8 body="42" allow=<none>
    greet status=200 ct=application/json; charset=utf-8 body="hi world" allow=<none>
    greet-encoded status=200 ct=application/json; charset=utf-8 body="hi hello there" allow=<none>
    double-missing status=400 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"invalid integer \"}}" allow=<none>
    double-bad status=400 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"invalid integer abc\"}}" allow=<none>
    |}]
;;

let%expect_test "mutation reads POST body" =
  show "add1" (post "/rpc/add1" "41");
  show "echo" (post "/rpc/echo" "hello rpc");
  show "add1-bad" (post "/rpc/add1" "abc");
  [%expect
    {|
    add1 status=200 ct=application/json; charset=utf-8 body="42" allow=<none>
    echo status=200 ct=application/json; charset=utf-8 body="hello rpc" allow=<none>
    add1-bad status=400 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"invalid integer abc\"}}" allow=<none>
    |}]
;;

let%expect_test "unknown procedure, nested path, and pass-through" =
  show "unknown" (get "/rpc/nope");
  show "nested" (get "/rpc/a/b");
  show "prefix-root" (get "/rpc");
  show "outside" (get "/other");
  [%expect
    {|
    unknown status=404 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"not_found\",\"message\":\"unknown procedure: nope\"}}" allow=<none>
    nested status=404 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"not_found\",\"message\":\"unknown procedure: a/b\"}}" allow=<none>
    prefix-root status=404 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"not_found\",\"message\":\"unknown procedure: \"}}" allow=<none>
    outside status=404 ct=<none> body="404 Not Found" allow=<none>
    |}]
;;

let%expect_test "wrong method returns 405 with Allow" =
  show "get-on-mutation" (get "/rpc/add1");
  show "post-on-query" (post "/rpc/ping" "");
  [%expect
    {|
    get-on-mutation status=405 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"method not allowed for this procedure\"}}" allow=POST
    post-on-query status=405 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"method not allowed for this procedure\"}}" allow=GET
    |}]
;;

let%expect_test "oversized mutation body returns 413" =
  let app = RPC.mount ~max_body_bytes:8 router (Ax.App.create ()) in
  let resp =
    Ax.Test.request ~body:(Body.of_string "123456789") app Method.Post "/rpc/add1"
  in
  show "too-large" resp;
  [%expect
    {|
    too-large status=413 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"request body too large: 9 bytes exceeds limit of 8 bytes\"}}" allow=<none>
    |}]
;;

let%expect_test "error codes map to statuses; messages are JSON-escaped" =
  List.iter
    (fun p -> show p (get ("/rpc/" ^ p)))
    [ "fail400"; "fail401"; "fail403"; "fail404"; "fail500" ];
  let esc =
    RPC.query "esc" ~input:RPC.unit ~output:RPC.unit (fun _ () ->
      Error { RPC.code = `Bad_request; message = "say \"hi\"\n\t\\ end" })
  in
  let app2 = RPC.mount (RPC.add esc RPC.empty) (Ax.App.create ()) in
  let resp = Ax.Test.request app2 Method.Get "/rpc/esc" in
  Printf.printf "escaped body=%S\n" (resp_body resp);
  [%expect
    {|
    fail400 status=400 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"bad_request\",\"message\":\"bad input\"}}" allow=<none>
    fail401 status=401 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"unauthorized\",\"message\":\"no auth\"}}" allow=<none>
    fail403 status=403 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"forbidden\",\"message\":\"denied\"}}" allow=<none>
    fail404 status=404 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"not_found\",\"message\":\"missing\"}}" allow=<none>
    fail500 status=500 ct=application/json; charset=utf-8 body="{\"error\":{\"code\":\"internal\",\"message\":\"boom\"}}" allow=<none>
    escaped body="{\"error\":{\"code\":\"bad_request\",\"message\":\"say \\\"hi\\\"\\n\\t\\\\ end\"}}"
    |}]
;;

let%expect_test "custom content_type and encode_error" =
  let app =
    RPC.mount
      ~content_type:"text/plain"
      ~encode_error:(fun e -> "ERR[" ^ e.RPC.message ^ "]")
      router
      (Ax.App.create ())
  in
  let resp = Ax.Test.request app Method.Get "/rpc/fail401" in
  Printf.printf
    "custom status=%d ct=%s body=%S\n"
    (status_code resp)
    (opt (rh resp "content-type"))
    (resp_body resp);
  [%expect {| custom status=401 ct=text/plain body="ERR[no auth]" |}]
;;

let%expect_test "prefix normalization and coexistence with app routes" =
  let sub = RPC.query "hi" ~input:RPC.unit ~output:RPC.string (fun _ () -> Ok "yo") in
  let app =
    Ax.App.create ()
    |> Ax.App.get "/hello" (fun _ -> Response.text "app-route")
    |> fun a -> RPC.mount ~prefix:"/api/" (RPC.add sub RPC.empty) a
  in
  show "api" (Ax.Test.request app Method.Get "/api/hi");
  show "app-route" (Ax.Test.request app Method.Get "/hello");
  [%expect
    {|
    api status=200 ct=application/json; charset=utf-8 body="yo" allow=<none>
    app-route status=200 ct=text/plain; charset=utf-8 body="app-route" allow=<none>
    |}]
;;

let%expect_test "Ax_rpc.call typed invocation and registration check" =
  let ctx =
    mk_ctx Method.Get "/" "" (headers [ "x-user", "alice" ]) Body.empty empty_params
  in
  (match RPC.call router ~ctx whoami () with
   | Ok s -> Printf.printf "whoami=%S\n" s
   | Error e -> Printf.printf "whoami-err=%s\n" e.RPC.message);
  (match RPC.call router ~ctx double 21 with
   | Ok n -> Printf.printf "double=%d\n" n
   | Error e -> Printf.printf "double-err=%s\n" e.RPC.message);
  (match RPC.call router whoami () with
   | Ok s -> Printf.printf "anon=%S\n" s
   | Error e -> Printf.printf "anon-err=%s\n" e.RPC.message);
  let unregistered =
    RPC.query "ghost" ~input:RPC.unit ~output:RPC.string (fun _ () -> Ok "x")
  in
  (try
     ignore (RPC.call router unregistered ());
     print_endline "ghost: no error"
   with
   | Invalid_argument msg -> Printf.printf "ghost: %s\n" msg);
  [%expect
    {|
    whoami="user:alice"
    double=42
    anon="anon"
    ghost: Ax_rpc.call: procedure not registered: ghost
    |}]
;;

let%expect_test "name validation and duplicate registration airlocks" =
  let check name =
    try
      ignore (RPC.query name ~input:RPC.unit ~output:RPC.unit (fun _ () -> Ok ()));
      name ^ ": ok"
    with
    | Invalid_argument _ -> name ^ ": invalid"
  in
  Printf.printf "%s\n" (check "");
  Printf.printf "%s\n" (check "a/b");
  Printf.printf "%s\n" (check "a?b");
  Printf.printf "%s\n" (check "has space");
  Printf.printf "%s\n" (check "ok-name_1.2");
  (try
     ignore (RPC.add ping router |> RPC.add ping);
     print_endline "dup: no error"
   with
   | Invalid_argument msg -> Printf.printf "dup: %s\n" msg);
  [%expect
    {|
    : invalid
    a/b: invalid
    a?b: invalid
    has space: invalid
    ok-name_1.2: ok
    dup: Ax_rpc.add: duplicate procedure ping
    |}]
;;

(* ---------- isomorphic client ---------- *)

let client_call app proc input =
  let wr = RPC.Client.encode_request proc input in
  let uri = RPC.Client.request_uri wr in
  let resp =
    match wr.RPC.Client.meth with
    | `GET -> Ax.Test.request ~headers:wr.RPC.Client.headers app Method.Get uri
    | `POST ->
      Ax.Test.request
        ~headers:wr.RPC.Client.headers
        ~body:(Body.of_string wr.RPC.Client.body)
        app
        Method.Post
        uri
  in
  RPC.Client.decode_response proc ~status:(status_code resp) ~body:(resp_body resp)
;;

let code_str = function
  | `Bad_request -> "bad_request"
  | `Unauthorized -> "unauthorized"
  | `Forbidden -> "forbidden"
  | `Not_found -> "not_found"
  | `Internal -> "internal"
;;

let show_client tag app proc input =
  match client_call app proc input with
  | Ok v ->
    let c = RPC.output_codec proc in
    Printf.printf "%s ok=%S\n" tag (c.RPC.encode v)
  | Error e -> Printf.printf "%s err=%s %S\n" tag (code_str e.RPC.code) e.RPC.message
;;

let%expect_test "client encode_request and request_uri wire format" =
  let wr = RPC.Client.encode_request greet "a&b=c?d/e f" in
  Printf.printf "query uri=%S\n" (RPC.Client.request_uri wr);
  Printf.printf
    "query meth=%s path=%S headers=%d body=%S\n"
    (match wr.RPC.Client.meth with
     | `GET -> "GET"
     | `POST -> "POST")
    wr.RPC.Client.path
    (List.length wr.RPC.Client.headers)
    wr.RPC.Client.body;
  let wr2 = RPC.Client.encode_request ~prefix:"/api/" add1 41 in
  Printf.printf "mut uri=%S\n" (RPC.Client.request_uri wr2);
  Printf.printf
    "mut ct=%S body=%S\n"
    (List.assoc "content-type" wr2.RPC.Client.headers)
    wr2.RPC.Client.body;
  let wr3 = RPC.Client.encode_request ping () in
  Printf.printf "unit uri=%S\n" (RPC.Client.request_uri wr3);
  [%expect
    {|
    query uri="/rpc/greet?input=a%26b%3Dc%3Fd%2Fe%20f"
    query meth=GET path="/rpc/greet" headers=0 body=""
    mut uri="/api/add1"
    mut ct="application/json; charset=utf-8" body="41"
    unit uri="/rpc/ping"
    |}]
;;

let%expect_test "client round-trips queries and mutations over HTTP" =
  show_client "ping" app ping ();
  show_client "double" app double 21;
  show_client "greet" app greet "a&b=c?d/e f";
  show_client "add1" app add1 41;
  show_client "echo" app echo "x y\nz";
  [%expect
    {|
    ping ok="pong"
    double ok="42"
    greet ok="hi a&b=c?d/e f"
    add1 ok="42"
    echo ok="x y\nz"
    |}]
;;

let%expect_test "client decodes error codes losslessly plus status fallback" =
  show_client "fail400" app (failp "fail400" `Bad_request "bad input") ();
  show_client "fail401" app (failp "fail401" `Unauthorized "no auth") ();
  show_client "fail403" app (failp "fail403" `Forbidden "denied") ();
  show_client "fail404" app (failp "fail404" `Not_found "missing") ();
  show_client "fail500" app (failp "fail500" `Internal "boom") ();
  let esc =
    RPC.query "esc" ~input:RPC.unit ~output:RPC.unit (fun _ () ->
      Error { RPC.code = `Bad_request; message = "say \"hi\"\n\t\\ end" })
  in
  let app2 = RPC.mount (RPC.add esc RPC.empty) (Ax.App.create ()) in
  show_client "escaped" app2 esc ();
  (match RPC.Client.decode_response ping ~status:502 ~body:"Bad Gateway" with
   | Ok _ -> print_endline "502: unexpected ok"
   | Error e -> Printf.printf "502 err=%s %S\n" (code_str e.RPC.code) e.RPC.message);
  (match RPC.Client.decode_response double ~status:200 ~body:"not an int" with
   | Ok _ -> print_endline "200-bad: unexpected ok"
   | Error e -> Printf.printf "200-bad err=%s %S\n" (code_str e.RPC.code) e.RPC.message);
  [%expect
    {|
    fail400 err=bad_request "bad input"
    fail401 err=unauthorized "no auth"
    fail403 err=forbidden "denied"
    fail404 err=not_found "missing"
    fail500 err=internal "boom"
    escaped err=bad_request "say \"hi\"\n\t\\ end"
    502 err=internal "Bad Gateway"
    200-bad err=internal "RPC output decode failed: invalid integer not an int"
    |}]
;;

let%expect_test "proc introspection and make_codec" =
  let kind_str = function
    | `Query -> "query"
    | `Mutation -> "mutation"
  in
  Printf.printf
    "double kind=%s add1 kind=%s\n"
    (kind_str (RPC.proc_kind double))
    (kind_str (RPC.proc_kind add1));
  let ic = RPC.input_codec double in
  Printf.printf
    "in decode=%s\n"
    (match ic.RPC.decode "21" with
     | Ok n -> "ok:" ^ string_of_int n
     | Error m -> "err:" ^ m);
  let oc = RPC.output_codec double in
  Printf.printf
    "out encode=%s decode=%s\n"
    (oc.RPC.encode 21)
    (match oc.RPC.decode "42" with
     | Ok n -> "ok:" ^ string_of_int n
     | Error m -> "err:" ^ m);
  let num =
    RPC.make_codec ~encode:string_of_int ~decode:(fun s ->
      match int_of_string_opt s with
      | Some n -> Ok n
      | None -> Error ("not a number: " ^ s))
  in
  Printf.printf
    "make_codec %s -> %s\n"
    (num.RPC.encode 7)
    (match num.RPC.decode (num.RPC.encode (-3)) with
     | Ok n -> "ok:" ^ string_of_int n
     | Error m -> "err:" ^ m);
  [%expect
    {|
    double kind=query add1 kind=mutation
    in decode=ok:21
    out encode=21 decode=ok:42
    make_codec 7 -> ok:-3
    |}]
;;

(* ---------- QCheck properties ---------- *)

let gen_char = QCheck.map (fun i -> Char.chr (i land 0xFF)) QCheck.int

let gen_bytes =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list_size (QCheck.Gen.int_range 0 200) gen_char)
;;

let%expect_test "echo mutation round-trips arbitrary byte strings" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"rpc echo round-trip" ~count:300 gen_bytes (fun s ->
       let resp = post "/rpc/echo" s in
       assert (status_code resp = 200);
       assert (resp_body resp = s);
       true));
  [%expect {| |}]
;;

let%expect_test "int and bool codecs round-trip through HTTP" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"rpc scalar round-trip"
       ~count:300
       (QCheck.pair QCheck.int QCheck.bool)
       (fun (n, b) ->
          let resp = get ("/rpc/double?input=" ^ string_of_int n) in
          assert (status_code resp = 200);
          assert (resp_body resp = string_of_int (n + n));
          let enc = RPC.bool.encode b in
          let app2 =
            RPC.mount
              (RPC.add
                 (RPC.mutation "b" ~input:RPC.bool ~output:RPC.bool (fun _ x -> Ok x))
                 RPC.empty)
              (Ax.App.create ())
          in
          let resp2 =
            Ax.Test.request ~body:(Body.of_string enc) app2 Method.Post "/rpc/b"
          in
          assert (status_code resp2 = 200);
          assert (RPC.bool.decode (resp_body resp2) = Ok b);
          true));
  [%expect {| |}]
;;

(* Every char in an escaped JSON string payload must be printable and every
   '"' must be backslash-escaped. *)
let json_string_well_formed mid =
  let n = String.length mid in
  let rec scan i =
    i >= n
    ||
    let c = mid.[i] in
    Char.code c >= 0x20 && (c <> '"' || (i > 0 && mid.[i - 1] = '\\')) && scan (i + 1)
  in
  scan 0
;;

let%expect_test "encode_error output is always well-formed JSON-ish" =
  let prefix = "{\"error\":{\"code\":\"bad_request\",\"message\":\"" in
  let suffix = "\"}}" in
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"encode_error escaping" ~count:300 gen_bytes (fun msg ->
       let p =
         RPC.query "m" ~input:RPC.unit ~output:RPC.unit (fun _ () ->
           Error { RPC.code = `Bad_request; message = msg })
       in
       let app = RPC.mount (RPC.add p RPC.empty) (Ax.App.create ()) in
       let out = resp_body (Ax.Test.request app Method.Get "/rpc/m") in
       assert (status_code (Ax.Test.request app Method.Get "/rpc/m") = 400);
       let n = String.length out in
       assert (n >= String.length prefix + String.length suffix);
       assert (String.sub out 0 (String.length prefix) = prefix);
       assert (String.sub out (n - String.length suffix) (String.length suffix) = suffix);
       let mid =
         String.sub
           out
           (String.length prefix)
           (n - String.length prefix - String.length suffix)
       in
       (* no raw control chars; every '"' inside must be backslash-escaped *)
       assert (json_string_well_formed mid);
       true));
  [%expect {| |}]
;;

let%expect_test "client recovers exact error code and message over HTTP" =
  let gen_code =
    QCheck.map
      (fun i ->
         [| `Bad_request; `Unauthorized; `Forbidden; `Not_found; `Internal |].(i mod 5))
      QCheck.nat
  in
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"rpc client error round-trip"
       ~count:300
       (QCheck.pair gen_code gen_bytes)
       (fun (code, msg) ->
          let p =
            RPC.query "f" ~input:RPC.unit ~output:RPC.unit (fun _ () ->
              Error { RPC.code; message = msg })
          in
          let app = RPC.mount (RPC.add p RPC.empty) (Ax.App.create ()) in
          match client_call app p () with
          | Error e ->
            assert (e.RPC.code = code);
            assert (e.RPC.message = msg);
            true
          | Ok _ -> false));
  [%expect {| |}]
;;

let echoq = RPC.query "echoq" ~input:RPC.string ~output:RPC.string (fun _ s -> Ok s)
let client_app = RPC.mount (RPC.empty |> RPC.add echoq |> RPC.add echo) (Ax.App.create ())

let%expect_test "client string round-trips query and mutation over HTTP" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"rpc client string round-trip" ~count:300 gen_bytes (fun s ->
       (match client_call client_app echoq s with
        | Ok v -> assert (v = s)
        | Error _ -> assert false);
       (match client_call client_app echo s with
        | Ok v -> assert (v = s)
        | Error _ -> assert false);
       true));
  [%expect {| |}]
;;
(* ---------- allocation budget (OxCaml) ---------- *)
let alloc_delta f =
  let a = (Gc.quick_stat ()).Gc.minor_words in
  f ();
  let b = (Gc.quick_stat ()).Gc.minor_words in
  let c = (Gc.quick_stat ()).Gc.minor_words in
  let d = (Gc.quick_stat ()).Gc.minor_words in
  int_of_float (b -. a) - int_of_float (d -. c)
let%expect_test "client decode_response allocation budget" =
  (* Warmup. *)
  ignore (RPC.Client.decode_response echo ~status:200 ~body:"warmup");
  ignore
    (RPC.Client.decode_response echo ~status:404
       ~body:"{\"error\":{\"code\":\"not_found\",\"message\":\"missing\"}}");
  let ok_words, ok_res =
    let r = ref (Error { RPC.code = `Internal; message = "unrun" }) in
    let w =
      alloc_delta (fun () -> r := RPC.Client.decode_response echo ~status:200 ~body:"hi")
    in
    (w, !r)
  in
  (match ok_res with
   | Ok "hi" -> ()
   | _ -> failwith "unexpected 200 decode");
  let err_words, err_res =
    let r = ref (Ok "unrun") in
    let w =
      alloc_delta (fun () ->
          r :=
            RPC.Client.decode_response echo ~status:404
              ~body:"{\"error\":{\"code\":\"not_found\",\"message\":\"missing proc\"}}")
    in
    (w, !r)
  in
  (match err_res with
   | Error { RPC.code = `Not_found; message = "missing proc" } -> ()
   | _ -> failwith "unexpected 404 decode");
  Printf.printf "decode200.words=%d decode404.words=%d\n" ok_words err_words;
  [%expect {| decode200.words=2 decode404.words=54 |}]
;;

(* ---------- F11: mount dispatches through real routes ---------- *)

let%expect_test "mount runs App.use middleware before RPC handlers" =
  let svc_key = Ax_core.Context.create_key "svc" in
  let get_svc =
    RPC.query "get_svc" ~input:RPC.unit ~output:RPC.string (fun ctx () ->
      Ok
        (match Ax_core.Context.get ctx svc_key with
         | Some s -> s
         | None -> "missing"))
  in
  let inject : Ax_core.Middleware.t =
    fun h ctx -> h (Ax_core.Context.set ctx svc_key "injected")
  in
  let app =
    Ax.App.create ()
    |> fun a -> RPC.mount (RPC.add get_svc RPC.empty) a |> Ax.App.use inject
  in
  let resp = Ax.App.handle app (Request.get "/rpc/get_svc" ~headers:(headers [])) in
  Printf.printf "status=%d body=%S\n" (status_code resp) (resp_body resp);
  [%expect {| status=200 body="injected" |}]
;;

let%expect_test "mount survives App.merge with base app" =
  let base = Ax.App.create () |> Ax.App.get "/hello" (fun _ -> Response.text "hi") in
  let rpc_app = RPC.mount (RPC.add ping RPC.empty) (Ax.App.create ()) in
  let merged = Ax.App.merge rpc_app base in
  let show method_ path =
    let resp =
      Ax.App.handle
        merged
        (Request.make
           method_
           (Request.Target.make path)
           Version.Http11
           (headers [])
           Body.empty)
    in
    Printf.printf
      "%s %s -> %d %S\n"
      (Method.to_string method_)
      path
      (status_code resp)
      (resp_body resp)
  in
  show Method.Get "/rpc/ping";
  show Method.Get "/hello";
  show Method.Get "/rpc/nope";
  [%expect
    {|
    GET /rpc/ping -> 200 "pong"
    GET /hello -> 200 "hi"
    GET /rpc/nope -> 404 "{\"error\":{\"code\":\"not_found\",\"message\":\"unknown procedure: nope\"}}"
    |}]
;;
