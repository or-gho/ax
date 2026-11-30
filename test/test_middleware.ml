open Ax_types
module MW = Middleware
open Core

(* ---------- helpers ---------- *)

let headers l = match Headers.of_list l with Ok h -> h | Error e -> failwith e

let empty_params = Router.Params.empty

let mk_ctx m path query req_headers body rp =
  let req =
    Request.make m (Request.Target.make path ~query) Version.Http11 req_headers body
  in
  Context.create req rp

let status_code resp = Status.code (Response.status resp)

let resp_body resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"

let rh resp name = Headers.get (Response.headers resp) name

let opt = function Some s -> s | None -> "<none>"

(* ---------- snapshot tests ---------- *)

let%expect_test "cors preflight short-circuits inner handler" =
  let count = ref 0 in
  let inner _ =
    incr count;
    Response.make Status.ok Headers.empty (Body.of_string "inner")
  in
  let mw = MW.Cors.make () in
  let ctx =
    mk_ctx Method.Options "/data" ""
      (headers
         [ ("origin", "https://a.com");
           ("access-control-request-method", "POST") ])
      Body.empty empty_params
  in
  let resp = mw inner ctx in
  Printf.printf "status=%d acao=%s allow-methods=%s count=%d\n"
    (status_code resp)
    (opt (rh resp "access-control-allow-origin"))
    (opt (rh resp "access-control-allow-methods"))
    !count;
  [%expect {| status=204 acao=* allow-methods=GET POST PUT DELETE PATCH HEAD OPTIONS count=0 |}]

let%expect_test "cors normal request preserves status and body" =
  let corsed =
    MW.Cors.make
      ~config:{ MW.Cors.default with allowed_origins = [ "https://a.com" ] }
      ()
  in
  let inner _ =
    Response.make Status.created
      (headers [ ("content-type", "text/plain") ])
      (Body.of_string "made")
  in
  let good =
    mk_ctx Method.Get "/r" ""
      (headers [ ("origin", "https://a.com") ]) Body.empty empty_params
  in
  let resp = corsed inner good in
  Printf.printf "allowed: status=%d acao=%s body=%S\n"
    (status_code resp)
    (opt (rh resp "access-control-allow-origin"))
    (resp_body resp);
  let evil =
    mk_ctx Method.Get "/r" ""
      (headers [ ("origin", "https://evil.com") ]) Body.empty empty_params
  in
  let resp2 = corsed inner evil in
  Printf.printf "denied: status=%d acao=%s body=%S\n"
    (status_code resp2)
    (opt (rh resp2 "access-control-allow-origin"))
    (resp_body resp2);
  [%expect {|
    allowed: status=201 acao=https://a.com body="made"
    denied: status=201 acao=<none> body="made"
    |}]

let%expect_test "auth bearer gate and principal injection" =
  let count = ref 0 in
  let key = Context.create_key "user" in
  let verify tok =
    if tok = "s3cret" then Ok ("u:" ^ tok)
    else Error (Response.make Status.unauthorized Headers.empty (Body.of_string "verify-no"))
  in
  let mw = MW.Auth.bearer ~key ~verify in
  let inner ctx =
    incr count;
    let p = Context.get ctx key in
    Response.make Status.ok Headers.empty
      (Body.of_string (match p with Some s -> "hi " ^ s | None -> "anon"))
  in
  let run hdrs =
    let before = !count in
    let ctx = mk_ctx Method.Get "/" "" (headers hdrs) Body.empty empty_params in
    let resp = mw inner ctx in
    Printf.printf "hdrs=%s -> status=%d body=%S count_delta=%d\n"
      (String.concat "," (List.map fst hdrs))
      (status_code resp) (resp_body resp) (!count - before)
  in
  run [];
  run [ ("authorization", "Basic abc") ];
  run [ ("authorization", "Bearer wrong") ];
  run [ ("authorization", "Bearer s3cret") ];
  [%expect {|
    hdrs= -> status=401 body="Unauthorized" count_delta=0
    hdrs=authorization -> status=401 body="Unauthorized" count_delta=0
    hdrs=authorization -> status=401 body="verify-no" count_delta=0
    hdrs=authorization -> status=200 body="hi u:s3cret" count_delta=1
    |}]

let%expect_test "logger emits method target status line" =
  let lines = ref [] in
  let mw = MW.Logger.make ~sink:(fun s -> lines := s :: !lines) () in
  let inner _ = Response.make Status.ok Headers.empty (Body.of_string "x") in
  let ctx =
    mk_ctx Method.Post "/items" "a=1"
      (headers [ ("x-req", "1") ]) Body.empty empty_params
  in
  ignore (mw inner ctx);
  let l = List.hd !lines in
  let i = String.rindex l '(' in
  Printf.printf "%S\n" (String.sub l 0 (i - 1));
  [%expect {| "POST /items?a=1 -> 200" |}]

(* ---------- QCheck properties ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int

let gen_token =
  let chars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~" in
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun i -> String.make 1 chars.[i mod String.length chars]) cs))
    (QCheck.list gen_natural)

let%expect_test "auth gate: handler never invoked on verify failure" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"auth gate"
       (QCheck.pair (QCheck.int_range 0 2) gen_token)
       (fun (case, tok) ->
         let count = ref 0 in
         let key = Context.create_key "k" in
         let deny =
           Response.make Status.forbidden Headers.empty (Body.of_string "deny")
         in
         let verify _ = Error deny in
         let mw = MW.Auth.bearer ~key ~verify in
         let inner _ = incr count; Response.make Status.ok Headers.empty Body.empty in
         let hdrs =
           match case with
           | 0 -> []
           | 1 -> [ ("authorization", "Basic abc") ]
           | _ -> [ ("authorization", "Bearer x" ^ tok) ]
         in
         let ctx = mk_ctx Method.Get "/" "" (headers hdrs) Body.empty empty_params in
         let resp = mw inner ctx in
         assert (!count = 0);
         let expected = if case = 2 then 403 else 401 in
         assert (status_code resp = expected);
         true));
  [%expect {| |}]

let gen_methods =
  let ms =
    [
      Method.Get; Method.Post; Method.Put; Method.Delete; Method.Patch;
      Method.Head; Method.Connect; Method.Trace;
    ]
  in
  QCheck.map (fun i -> List.nth ms (i mod List.length ms)) gen_natural

let gen_status =
  QCheck.map
    (fun i ->
      match Status.of_int (100 + (i mod 500)) with
      | Some s -> s
      | None -> Status.ok)
    gen_natural

let%expect_test "cors preserves inner status on non-OPTIONS requests" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"cors status preservation"
       (QCheck.pair (QCheck.pair gen_methods gen_status) QCheck.bool)
       (fun ((m, s), has_origin) ->
         let count = ref 0 in
         let corsed = MW.Cors.make () in
         let inner _ =
           incr count;
           Response.make s Headers.empty (Body.of_string "payload")
         in
         let hs =
           if has_origin then headers [ ("origin", "https://a.com") ] else Headers.empty
         in
         let ctx = mk_ctx m "/p" "" hs Body.empty empty_params in
         let resp = corsed inner ctx in
         assert (!count = 1);
         assert (status_code resp = Status.code s);
         assert (Status.code (Response.status resp) >= 100);
         assert (Status.code (Response.status resp) <= 599);
         assert (resp_body resp = "payload");
         true));
  [%expect {| |}]

(* ---------- minor_words hot-path snapshot (full pipeline) ---------- *)

let%expect_test "minor_words hot path — Cors + Logger + App.handle" =
  let app =
    App.create ()
    |> App.use (MW.Logger.make ~sink:(fun _ -> ()) ())
    |> App.use (MW.Cors.make ())
    |> App.get "/users/:id" (fun _ -> Response.text "ok")
  in
  let req =
    Request.get "/users/42" ~query:"page=3"
      ~headers:(Headers.of_list_exn [ ("host", "x") ])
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
  [%expect {| minor_words_delta=16125 |}]
