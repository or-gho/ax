open Ax_types
module MW = Ax_middleware
open Ax_core

(* ---------- helpers ---------- *)

let headers l = match Headers.of_list l with Ok h -> h | Error e -> failwith e

let empty_params = Ax_router.Params.empty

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

let contains_sub s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  n > 0 && go 0

(* ---------- snapshot tests ---------- *)

let%expect_test "cors preflight short-circuits inner handler" =
  let count = ref 0 in
  let inner _ =
    incr count;
    Response.make Status.ok Headers.empty (Body.of_bytes "inner")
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
      (Body.of_bytes "made")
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
    else Error (Response.make Status.unauthorized Headers.empty (Body.of_bytes "verify-no"))
  in
  let mw = MW.Auth.bearer ~key ~verify in
  let inner ctx =
    incr count;
    let p = Context.get ctx key in
    Response.make Status.ok Headers.empty
      (Body.of_bytes (match p with Some s -> "hi " ^ s | None -> "anon"))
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
  let inner _ = Response.make Status.ok Headers.empty (Body.of_bytes "x") in
  let ctx =
    mk_ctx Method.Post "/items" "a=1"
      (headers [ ("x-req", "1") ]) Body.empty empty_params
  in
  ignore (mw inner ctx);
  let l = List.hd !lines in
  let i = String.rindex l '(' in
  Printf.printf "%S\n" (String.sub l 0 (i - 1));
  [%expect {| "POST /items?a=1 -> 200" |}]

let%expect_test "logger structured entry telemetry" =
  let entries = ref [] in
  let mw = MW.Logger.structured ~on_entry:(fun e -> entries := e :: !entries) in
  (* Request-header request id; fixed body -> Some bytes. *)
  let inner1 _ = Response.text "hello" in
  let ctx1 =
    mk_ctx
      Method.Get
      "/users/42"
      ""
      (headers [ "x-request-id", "req-1" ])
      Body.empty
      empty_params
  in
  ignore (mw inner1 ctx1);
  (* Response-header request id wins; stream body -> None bytes. *)
  let inner2 _ =
    Response.stream
      ~headers:(headers [ "x-request-id", "resp-2" ])
      ~content_type:"text/plain"
      (fun () -> Some "chunk")
  in
  let ctx2 =
    mk_ctx
      Method.Post
      "/upload"
      ""
      (headers [ "x-request-id", "req-2" ])
      (Body.of_string "data")
      empty_params
  in
  ignore (mw inner2 ctx2);
  List.iter
    (fun e ->
       Printf.printf
         "m=%s p=%s s=%d rid=%s bytes=%s dur_ok=%b\n"
         (Method.to_string e.MW.Logger.method_)
         e.MW.Logger.path
         e.MW.Logger.status
         (opt e.MW.Logger.request_id)
         (match e.MW.Logger.response_bytes with
          | Some n -> string_of_int n
          | None -> "none")
         (e.MW.Logger.duration_us >= 0))
    (List.rev !entries);
  [%expect
    {|
    m=GET p=/users/42 s=200 rid=req-1 bytes=5 dur_ok=true
    m=POST p=/upload s=200 rid=resp-2 bytes=none dur_ok=true
    |}]
;;

let%expect_test "logger format_entry escapes log injection" =
  let e : MW.Logger.entry =
    { method_ = Method.Get
    ; path = "/a b\r\nX-Injected: 1"
    ; status = 200
    ; duration_us = 42
    ; request_id = Some "id\"with\\esc\n"
    ; response_bytes = None
    }
  in
  Printf.printf "%s\n" (MW.Logger.format_entry e);
  let e2 = { e with path = "/plain"; request_id = None; response_bytes = Some 7 } in
  Printf.printf "%s\n" (MW.Logger.format_entry e2);
  [%expect
    {|
    method=GET path="/a b\r\nX-Injected: 1" status=200 duration_us=42 request_id="id\"with\\esc\n" bytes=-
    method=GET path=/plain status=200 duration_us=42 request_id=- bytes=7
    |}]
;;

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
           Response.make Status.forbidden Headers.empty (Body.of_bytes "deny")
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
           Response.make s Headers.empty (Body.of_bytes "payload")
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

(* ---------- E3: Recover / Request_id / Security_headers / Static ---------- *)

let%expect_test "recover catches handler exceptions -> 500" =
  let mw = MW.Recover.default in
  let boom _ = failwith "boom-secret-detail" in
  let ctx = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  let resp = mw boom ctx in
  let body = resp_body resp in
  Printf.printf "status=%d body=%S leak=%b\n" (status_code resp) body
    (contains_sub body "boom");
  let custom =
    MW.Recover.layer ~on_error:(fun _ctx e _bt ->
        Response.make Status.internal_error Headers.empty
          (Body.of_string ("custom:" ^ Printexc.to_string e))) ()
  in
  let resp2 = custom boom ctx in
  Printf.printf "custom: status=%d body=%S\n" (status_code resp2)
    (resp_body resp2);
  [%expect {|
    status=500 body="Internal Server Error" leak=false
    custom: status=500 body="custom:Failure(\"boom-secret-detail\")"
    |}]

let%expect_test "request_id generates, preserves, sanitizes" =
  let n = ref 0 in
  let mw =
    MW.Request_id.layer ~generate:(fun () -> incr n; "gen-" ^ string_of_int !n) ()
  in
  let inner ctx =
    let rid = MW.Request_id.get ctx in
    Response.make Status.ok Headers.empty
      (Body.of_string (match rid with Some s -> "rid=" ^ s | None -> "none"))
  in
  let run hdrs =
    let ctx = mk_ctx Method.Get "/" "" (headers hdrs) Body.empty empty_params in
    let resp = mw inner ctx in
    let rid = rh resp "x-request-id" in
    Printf.printf "in=%S -> hdr=%S body=%S\n"
      (String.concat "," (List.map fst hdrs))
      (opt rid)
      (resp_body resp)
  in
  run [];
  run [ ("x-request-id", "abc-123") ];
  run [ ("x-request-id", "abc def") ];
  run [ ("x-request-id", "a\tb") ];
  [%expect {|
    in="" -> hdr="gen-1" body="rid=gen-1"
    in="x-request-id" -> hdr="abc-123" body="rid=abc-123"
    in="x-request-id" -> hdr="gen-2" body="rid=gen-2"
    in="x-request-id" -> hdr="gen-3" body="rid=gen-3"
    |}]

let%expect_test "security_headers adds defaults, keeps handler overrides" =
  let mw = MW.Security_headers.default in
  let ctx = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  let resp = mw (fun _ -> Response.text "ok") ctx in
  Printf.printf "defaults: nosniff=%s frame=%s referrer=%s perms=%s\n"
    (opt (rh resp "x-content-type-options"))
    (opt (rh resp "x-frame-options"))
    (opt (rh resp "referrer-policy"))
    (opt (rh resp "permissions-policy"));
  let override =
    mw
      (fun _ ->
        Response.with_header "x-frame-options" "SAMEORIGIN" (Response.text "ok"))
      ctx
  in
  Printf.printf "override frame=%s nosniff=%s\n"
    (opt (rh override "x-frame-options"))
    (opt (rh override "x-content-type-options"));
  [%expect {|
    defaults: nosniff=nosniff frame=DENY referrer=strict-origin-when-cross-origin perms=geolocation=(), microphone=(), camera=()
    override frame=SAMEORIGIN nosniff=nosniff
    |}]

(* ---------- Static file server ---------- *)

let write_file path s =
  let oc = open_out_bin path in
  output_string oc s;
  close_out oc

let static_dir_pid = Printf.sprintf "ax-e3-%d" (Unix.getpid ())

let with_static_dir (f : string -> unit) : unit =
  let base = Filename.get_temp_dir_name () in
  let dir = Filename.concat base static_dir_pid in
  let outside = Filename.concat base (static_dir_pid ^ "-outside.txt") in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
  write_file (Filename.concat dir "index.html") "<h1>hi</h1>";
  write_file (Filename.concat dir "style.css") "body{}";
  write_file (Filename.concat dir "app.js") "let x=1;";
  write_file (Filename.concat dir "data.json") "{\"a\":1}";
  write_file (Filename.concat dir "icon.svg") "<svg/>";
  write_file outside "top-secret";
  Unix.symlink outside (Filename.concat dir "escape");
  let cleanup () =
    List.iter
      (fun n ->
        try Unix.unlink (Filename.concat dir n) with Unix.Unix_error _ -> ())
      [ "index.html"; "style.css"; "app.js"; "data.json"; "icon.svg"; "escape" ];
    (try Unix.unlink outside with Unix.Unix_error _ -> ());
    (try Unix.rmdir dir with Unix.Unix_error _ -> ())
  in
  let result = try Ok (f dir) with e -> Error e in
  cleanup ();
  match result with Ok () -> () | Error e -> raise e

let static_mw dir = MW.Static.serve ~prefix:"/assets" ~root:dir

let static_ctx m path hdrs =
  mk_ctx m path "" (headers hdrs) Body.empty empty_params

let%expect_test "static serves mime types, etag, head, 304, traversal blocked" =
  with_static_dir (fun dir ->
      let mw = static_mw dir in
      let show m path hdrs =
        let ctx = static_ctx m path hdrs in
        let resp = mw (fun _ -> Response.text "PASSTHROUGH") ctx in
        Printf.printf "%s %s -> %d ct=%s len=%s etag=%b body=%S\n"
          (Method.to_string m) path (status_code resp)
          (opt (rh resp "content-type"))
          (opt (rh resp "content-length"))
          (rh resp "etag" <> None)
          (resp_body resp)
      in
      show Method.Get "/assets/app.js" [];
      show Method.Get "/assets/style.css" [];
      show Method.Get "/assets/data.json" [];
      show Method.Get "/assets/icon.svg" [];
      show Method.Get "/assets" [];
      show Method.Head "/assets/app.js" [];
      show Method.Post "/assets/app.js" [];
      show Method.Get "/other/app.js" [];
      show Method.Get "/assets/../secret.txt" [];
      show Method.Get "/assets/%2e%2e/secret.txt" [];
      show Method.Get "/assets/escape" [];
      show Method.Get "/assets/a\x00b" [];
      show Method.Get "/assets/missing.txt" []);
  [%expect {|
    GET /assets/app.js -> 200 ct=text/javascript; charset=utf-8 len=8 etag=true body="let x=1;"
    GET /assets/style.css -> 200 ct=text/css; charset=utf-8 len=6 etag=true body="body{}"
    GET /assets/data.json -> 200 ct=application/json len=7 etag=true body="{\"a\":1}"
    GET /assets/icon.svg -> 200 ct=image/svg+xml len=6 etag=true body="<svg/>"
    GET /assets -> 200 ct=text/html; charset=utf-8 len=11 etag=true body="<h1>hi</h1>"
    HEAD /assets/app.js -> 200 ct=text/javascript; charset=utf-8 len=8 etag=true body=""
    POST /assets/app.js -> 405 ct=text/plain len=<none> etag=false body="405 Method Not Allowed"
    GET /other/app.js -> 200 ct=text/plain; charset=utf-8 len=<none> etag=false body="PASSTHROUGH"
    GET /assets/../secret.txt -> 403 ct=text/plain len=<none> etag=false body="403 Forbidden"
    GET /assets/%2e%2e/secret.txt -> 403 ct=text/plain len=<none> etag=false body="403 Forbidden"
    GET /assets/escape -> 403 ct=text/plain len=<none> etag=false body="403 Forbidden"
    GET /assets/a b -> 403 ct=text/plain len=<none> etag=false body="403 Forbidden"
    GET /assets/missing.txt -> 404 ct=text/plain len=<none> etag=false body="404 Not Found"
    |}]

let%expect_test "static etag 304 on if-none-match" =
  with_static_dir (fun dir ->
    let mw = static_mw dir in
    let ctx = static_ctx Method.Get "/assets/app.js" [] in
    let resp = mw (fun _ -> Response.text "PT") ctx in
    let etag = opt (rh resp "etag") in
    let etag_len =
      match rh resp "etag" with
      | Some e -> String.length e
      | None -> 0
    in
    Printf.printf "first: %d etag_len=%d\n" (status_code resp) etag_len;
    let ctx2 = static_ctx Method.Get "/assets/app.js" [ "if-none-match", etag ] in
    let resp2 = mw (fun _ -> Response.text "PT") ctx2 in
    Printf.printf
      "cached: %d etag_match=%b body=%S\n"
      (status_code resp2)
      (rh resp2 "etag" = rh resp "etag")
      (resp_body resp2));
  [%expect
    {|
    first: 200 etag_len=22
    cached: 304 etag_match=true body=""
    |}]
;;

(* ---------- E3 QCheck properties ---------- *)

let gen_char = QCheck.map (fun i -> Char.chr (i land 0xFF)) gen_natural

let gen_bytes =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list_size (QCheck.Gen.int_range 0 60) gen_char)

let%expect_test "format_entry never emits raw control bytes" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"format_entry sanitizes control chars"
       ~count:500
       (QCheck.pair gen_bytes gen_bytes)
       (fun (path, rid) ->
          let e : MW.Logger.entry =
            { method_ = Method.Get
            ; path
            ; status = 200
            ; duration_us = 0
            ; request_id = (if rid = "" then None else Some rid)
            ; response_bytes = None
            }
          in
          let s = MW.Logger.format_entry e in
          assert (not (String.contains s '\n'));
          assert (not (String.contains s '\r'));
          assert (not (String.contains s '\000'));
          true));
  [%expect {| |}]
;;

let gen_bad_path =
  let toks = [ ".."; "\\"; "\x00"; "a/../b"; "..\\"; "../" ] in
  QCheck.map
    (fun (i, s) -> "/assets/" ^ List.nth toks (i mod List.length toks) ^ s)
    (QCheck.pair gen_natural gen_bytes)

let%expect_test "static traversal never returns 200" =
  with_static_dir (fun dir ->
      let mw = static_mw dir in
      QCheck.Test.check_exn
        (QCheck.Test.make ~name:"static traversal negative" ~count:500
           gen_bad_path
           (fun path ->
             let ctx = static_ctx Method.Get path [] in
             let resp = mw (fun _ -> Response.text "PT") ctx in
             assert (status_code resp <> 200);
             assert (status_code resp <> 304);
             true)));
  [%expect {| |}]

let dir_ctx m path hdrs = mk_ctx m path "" (headers hdrs) Body.empty empty_params

let%expect_test "static dir handler: index, mime, head, 405, 404" =
  with_static_dir (fun dir ->
    let h = MW.Static.dir ~prefix:"/assets" dir in
    let show m path hdrs =
      let resp = h (dir_ctx m path hdrs) in
      Printf.printf
        "%s %s -> %d ct=%s len=%s cr=%s body=%S\n"
        (Method.to_string m)
        path
        (status_code resp)
        (opt (rh resp "content-type"))
        (opt (rh resp "content-length"))
        (opt (rh resp "content-range"))
        (resp_body resp)
    in
    show Method.Get "/assets/" [];
    show Method.Get "/assets/app.js" [];
    show Method.Head "/assets/app.js" [];
    show Method.Post "/assets/app.js" [];
    show Method.Get "/assets/missing.txt" [];
    show Method.Get "/other/app.js" [];
    show Method.Get "/assets/%ZZ" [];
    show Method.Get "/assets/%2" []);
  [%expect
    {|
    GET /assets/ -> 200 ct=text/html; charset=utf-8 len=11 cr=<none> body="<h1>hi</h1>"
    GET /assets/app.js -> 200 ct=text/javascript; charset=utf-8 len=8 cr=<none> body="let x=1;"
    HEAD /assets/app.js -> 200 ct=text/javascript; charset=utf-8 len=8 cr=<none> body=""
    POST /assets/app.js -> 405 ct=text/plain len=<none> cr=<none> body="405 Method Not Allowed"
    GET /assets/missing.txt -> 404 ct=text/plain len=<none> cr=<none> body="404 Not Found"
    GET /other/app.js -> 404 ct=text/plain len=<none> cr=<none> body="404 Not Found"
    GET /assets/%ZZ -> 400 ct=text/plain len=<none> cr=<none> body="400 Bad Request"
    GET /assets/%2 -> 400 ct=text/plain len=<none> cr=<none> body="400 Bad Request"
    |}]
;;

let%expect_test "static dir handler: traversal airlock, etag 304, ranges, 413" =
  with_static_dir (fun dir ->
    let h = MW.Static.dir ~prefix:"/assets" dir in
    let get path hdrs = h (dir_ctx Method.Get path hdrs) in
    List.iter
      (fun p -> Printf.printf "%s -> %d\n" p (status_code (get p [])))
      [ "/assets/../secret.txt"
      ; "/assets/%2e%2e/secret.txt"
      ; "/assets/%252e%252e/secret.txt"
      ; "/assets/escape"
      ; "/assets/a\\b"
      ; "/assets/./app.js"
      ];
    let r1 = get "/assets/app.js" [] in
    let etag = opt (rh r1 "etag") in
    Printf.printf
      "etag_len=%d strong=%b\n"
      (String.length etag)
      (String.length etag > 0 && etag.[0] = '"');
    let r2 = get "/assets/app.js" [ "if-none-match", etag ] in
    Printf.printf "if-none-match -> %d body=%S\n" (status_code r2) (resp_body r2);
    let r3 = get "/assets/app.js" [ "range", "bytes=0-4" ] in
    Printf.printf
      "range 0-4 -> %d cr=%s body=%S\n"
      (status_code r3)
      (opt (rh r3 "content-range"))
      (resp_body r3);
    let r4 = get "/assets/app.js" [ "range", "bytes=50-60" ] in
    Printf.printf
      "range 50-60 -> %d cr=%s\n"
      (status_code r4)
      (opt (rh r4 "content-range"));
    let small = MW.Static.dir ~prefix:"/assets" ~max_file_bytes:4 dir in
    let r5 = small (dir_ctx Method.Get "/assets/app.js" []) in
    Printf.printf "max4 -> %d\n" (status_code r5));
  [%expect
    {|
    /assets/../secret.txt -> 403
    /assets/%2e%2e/secret.txt -> 403
    /assets/%252e%252e/secret.txt -> 404
    /assets/escape -> 403
    /assets/a\b -> 403
    /assets/./app.js -> 403
    etag_len=22 strong=false
    if-none-match -> 304 body=""
    range 0-4 -> 206 cr=bytes 0-4/8 body="let x"
    range 50-60 -> 416 cr=bytes */8
    max4 -> 413
    |}]
;;

let%expect_test "static dir: head+range, if-range, empty-file range, weak etag" =
  with_static_dir (fun dir ->
    let oc = open_out (Filename.concat dir "empty.txt") in
    close_out oc;
    let h = MW.Static.dir ~prefix:"/assets" dir in
    let get m path hdrs = h (dir_ctx m path hdrs) in
    let r1 = get Method.Get "/assets/app.js" [] in
    let etag = opt (rh r1 "etag") in
    let weak =
      match rh r1 "etag" with
      | Some e -> String.length e > 2 && String.sub e 0 2 = "W/"
      | None -> false
    in
    Printf.printf "weak_etag=%b\n" weak;
    let r2 = get Method.Head "/assets/app.js" [ "range", "bytes=0-4" ] in
    Printf.printf
      "head+range -> %d cr=%s len=%s body=%S\n"
      (status_code r2)
      (opt (rh r2 "content-range"))
      (opt (rh r2 "content-length"))
      (resp_body r2);
    (* RFC 9110 §13.1.5: weak validators never satisfy If-Range — our
       etag is weak, so even echoing it back disables Range (200). *)
    let r3 = get Method.Get "/assets/app.js" [ "range", "bytes=0-4"; "if-range", etag ] in
    Printf.printf
      "if-range weak-etag -> %d cr=%s len=%s body=%S\n"
      (status_code r3)
      (opt (rh r3 "content-range"))
      (opt (rh r3 "content-length"))
      (resp_body r3);
    let r4 =
      get Method.Get "/assets/app.js" [ "range", "bytes=0-4"; "if-range", "W/\"stale\"" ]
    in
    Printf.printf
      "if-range W/ literal -> %d cr=%s len=%s\n"
      (status_code r4)
      (opt (rh r4 "content-range"))
      (opt (rh r4 "content-length"));
    let r5 = get Method.Get "/assets/empty.txt" [ "range", "bytes=-5" ] in
    Printf.printf
      "empty suffix range -> %d cr=%s len=%s body=%S\n"
      (status_code r5)
      (opt (rh r5 "content-range"))
      (opt (rh r5 "content-length"))
      (resp_body r5);
    try Unix.unlink (Filename.concat dir "empty.txt") with
    | Unix.Unix_error _ -> ());
  [%expect
    {|
    weak_etag=true
    head+range -> 200 cr=<none> len=8 body=""
    if-range weak-etag -> 200 cr=<none> len=8 body="let x=1;"
    if-range W/ literal -> 200 cr=<none> len=8
    empty suffix range -> 200 cr=<none> len=0 body=""
    |}]
;;

let gen_incoming_id =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list_size (QCheck.Gen.int_range 0 140) gen_char)

let%expect_test "request_id response header always wire-safe" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"request id wire safety" ~count:500
       gen_incoming_id
       (fun incoming ->
         let hs =
           match Headers.of_list [ ("x-request-id", incoming) ] with
           | Ok h -> h
           | Error _ -> Headers.empty
         in
         let ctx = mk_ctx Method.Get "/" "" hs Body.empty empty_params in
         let resp = MW.Request_id.default (fun _ -> Response.text "ok") ctx in
         (match rh resp "x-request-id" with
          | Some v ->
            assert (String.length v > 0);
            assert (String.length v <= 128);
            assert
              (not
                 (String.exists
                    (fun c -> c = '\r' || c = '\n' || c = '\x00')
                    v))
          | None -> assert false);
         true));
  [%expect {| |}]

(* ---------- Rate_limit ---------- *)

let rl_app ?(capacity = 2) ?(refill = 1) ?(max_keys = 10) ~now key_headers () =
  let cfg =
    { MW.Rate_limit.default_config with
      capacity
    ; refill_per_sec = refill
    ; max_keys
    ; now_ms = (fun () -> !now)
    }
  in
  let key =
    match key_headers with
    | Some kh ->
      fun ctx ->
        (match Context.header ctx kh with
         | Some v -> v
         | None -> "global")
    | None -> MW.Rate_limit.default_config.key
  in
  MW.Rate_limit.layer ~config:{ cfg with key } () (fun _ -> Response.text "ok")
;;

let rl_req ?xff () =
  let hs =
    match xff with
    | Some v -> headers [ "x-forwarded-for", v ]
    | None -> Headers.empty
  in
  mk_ctx Method.Get "/" "" hs Body.empty empty_params
;;

let%expect_test "rate_limit burst exhaustion, retry-after, refill" =
  let now = ref 0L in
  let app = rl_app ~now None () in
  let show tag resp =
    Printf.printf
      "%s status=%d limit=%s rem=%s retry=%s\n"
      tag
      (status_code resp)
      (opt (rh resp "x-ratelimit-limit"))
      (opt (rh resp "x-ratelimit-remaining"))
      (opt (rh resp "retry-after"))
  in
  show "t0-a" (app (rl_req ()));
  (* allowed, rem=1 *)
  show "t0-b" (app (rl_req ()));
  (* allowed, rem=0 *)
  show "t0-c" (app (rl_req ()));
  (* 429 *)
  now := Int64.add !now 1000L;
  show "t1-a" (app (rl_req ()));
  (* 1 token refilled -> allowed rem=0 *)
  show "t1-b" (app (rl_req ()));
  (* 429 again *)
  now := Int64.add !now 2000L;
  show "t3-a" (app (rl_req ()));
  (* full again -> rem=1 *)
  [%expect
    {|
    t0-a status=200 limit=2 rem=1 retry=<none>
    t0-b status=200 limit=2 rem=0 retry=<none>
    t0-c status=429 limit=2 rem=0 retry=1
    t1-a status=200 limit=2 rem=0 retry=<none>
    t1-b status=429 limit=2 rem=0 retry=1
    t3-a status=200 limit=2 rem=1 retry=<none>
    |}]
;;

let%expect_test "rate_limit keys on first x-forwarded-for hop" =
  let now = ref 0L in
  let app = rl_app ~capacity:1 ~now None () in
  let show tag resp =
    Printf.printf
      "%s status=%d rem=%s\n"
      tag
      (status_code resp)
      (opt (rh resp "x-ratelimit-remaining"))
  in
  show "xff-a" (app (rl_req ~xff:"1.1.1.1, 2.2.2.2" ()));
  (* allowed *)
  show "xff-a2" (app (rl_req ~xff:"1.1.1.1, 9.9.9.9" ()));
  (* same first hop -> 429 *)
  show "xff-b" (app (rl_req ~xff:"5.6.7.8" ()));
  (* new key -> allowed *)
  show "global-1" (app (rl_req ()));
  (* "global" bucket -> allowed *)
  show "global-2" (app (rl_req ()));
  (* -> 429 *)
  [%expect
    {|
    xff-a status=200 rem=0
    xff-a2 status=429 rem=0
    xff-b status=200 rem=0
    global-1 status=200 rem=0
    global-2 status=429 rem=0
    |}]
;;

let%expect_test "rate_limit max_keys evicts stalest bucket" =
  let now = ref 0L in
  let app = rl_app ~capacity:10 ~max_keys:2 ~now None () in
  let hit k = app (rl_req ~xff:k ()) in
  for _ = 1 to 5 do
    ignore (hit "a") (* t=0 -> a holds 5000 milli, last=0 *)
  done;
  now := 100L;
  for _ = 1 to 5 do
    ignore (hit "b") (* t=100 -> b holds 5000 milli, last=100 *)
  done;
  now := 200L;
  let show tag resp =
    Printf.printf
      "%s status=%d rem=%s\n"
      tag
      (status_code resp)
      (opt (rh resp "x-ratelimit-remaining"))
  in
  show "c-new" (hit "c");
  (* table full -> evicts a (stale last=0) *)
  show "b-kept" (hit "b");
  (* b retained: topped=5100 -> rem=4 *)
  show "a-gone" (hit "a");
  (* a was evicted -> fresh bucket -> rem=9 *)
  [%expect
    {|
    c-new status=200 rem=9
    b-kept status=200 rem=4
    a-gone status=200 rem=9
    |}]
;;

(* ---------- Etag ---------- *)

let etag_ctx ?(headers = Headers.empty) m path =
  mk_ctx m path "" headers Body.empty empty_params
;;

let etag_inner _ =
  Response.make
    Status.ok
    (headers
       [ "content-type", "text/plain"
       ; "cache-control", "max-age=60"
       ; "vary", "Accept-Encoding"
       ; "expires", "Wed, 21 Oct 2030 07:28:00 GMT"
       ; "last-modified", "Tue, 15 Nov 1994 12:45:26 GMT"
       ; "x-custom", "drop-me"
       ])
    (Body.of_string "hello")
;;

let%expect_test "etag emits digest; if-none-match -> 304 preserving cache headers" =
  let app = MW.Etag.layer () etag_inner in
  let resp1 = app (etag_ctx Method.Get "/r") in
  let et = opt (rh resp1 "etag") in
  Printf.printf
    "first status=%d etag=%s body=%S\n"
    (status_code resp1)
    et
    (resp_body resp1);
  let resp2 = app (etag_ctx Method.Get "/r" ~headers:(headers [ "if-none-match", et ])) in
  Printf.printf
    "match status=%d body=%S etag=%s cc=%s vary=%s exp=%s lm=%s custom=%s ct=%s\n"
    (status_code resp2)
    (resp_body resp2)
    (opt (rh resp2 "etag"))
    (opt (rh resp2 "cache-control"))
    (opt (rh resp2 "vary"))
    (opt (rh resp2 "expires"))
    (opt (rh resp2 "last-modified"))
    (opt (rh resp2 "x-custom"))
    (opt (rh resp2 "content-type"));
  [%expect
    {|
    first status=200 etag="a430d84680aabd0b" body="hello"
    match status=304 body="" etag="a430d84680aabd0b" cc=max-age=60 vary=Accept-Encoding exp=Wed, 21 Oct 2030 07:28:00 GMT lm=Tue, 15 Nov 1994 12:45:26 GMT custom=<none> ct=<none>
    |}]
;;

let%expect_test "etag if-none-match star, list, weak comparison" =
  let app = MW.Etag.layer () etag_inner in
  let resp1 = app (etag_ctx Method.Get "/r") in
  let et = Option.get (rh resp1 "etag") in
  let weak_et = "W/" ^ et in
  let show tag inm =
    let resp =
      app (etag_ctx Method.Get "/r" ~headers:(headers [ "if-none-match", inm ]))
    in
    Printf.printf "%s -> status=%d\n" tag (status_code resp)
  in
  show "star" "*";
  show "exact" et;
  show "weak-prefix" weak_et;
  show "list-with-weak" ("\"bogus\", " ^ weak_et ^ ", \"other\"");
  show "list-no-match" "\"bogus\", \"other\"";
  [%expect
    {|
    star -> status=304
    exact -> status=304
    weak-prefix -> status=304
    list-with-weak -> status=304
    list-no-match -> status=200
    |}]
;;

let%expect_test "etag weak emission still matches strong if-none-match" =
  let app = MW.Etag.layer ~weak:true () etag_inner in
  let resp1 = app (etag_ctx Method.Get "/r") in
  let et = Option.get (rh resp1 "etag") in
  Printf.printf "weak etag=%s\n" et;
  let strong_form = String.sub et 2 (String.length et - 2) in
  let resp2 =
    app (etag_ctx Method.Get "/r" ~headers:(headers [ "if-none-match", strong_form ]))
  in
  Printf.printf "strong-candidate status=%d\n" (status_code resp2);
  [%expect
    {|
    weak etag=W/"a430d84680aabd0b"
    strong-candidate status=304
    |}]
;;

let%expect_test "etag preserves handler-set etag and evaluates it" =
  let inner _ =
    Response.make
      Status.ok
      (headers [ "etag", "\"custom-1\""; "cache-control", "no-cache" ])
      (Body.of_string "data")
  in
  let app = MW.Etag.layer () inner in
  let resp1 = app (etag_ctx Method.Get "/r") in
  Printf.printf "first etag=%s status=%d\n" (opt (rh resp1 "etag")) (status_code resp1);
  let resp2 =
    app (etag_ctx Method.Get "/r" ~headers:(headers [ "if-none-match", "\"custom-1\"" ]))
  in
  Printf.printf
    "match status=%d cc=%s body=%S\n"
    (status_code resp2)
    (opt (rh resp2 "cache-control"))
    (resp_body resp2);
  let resp3 =
    app (etag_ctx Method.Get "/r" ~headers:(headers [ "if-none-match", "\"other\"" ]))
  in
  Printf.printf "miss status=%d etag=%s\n" (status_code resp3) (opt (rh resp3 "etag"));
  [%expect
    {|
    first etag="custom-1" status=200
    match status=304 cc=no-cache body=""
    miss status=200 etag="custom-1"
    |}]
;;

let%expect_test "etag bypasses POST, streams, and non-2xx" =
  let inner ctx =
    let path =
      Ax_types.Request.Target.path (Ax_types.Request.target (Context.request ctx))
    in
    if path = "/stream"
    then Response.make Status.ok Headers.empty (Body.of_stream (fun () -> Ok (Some "x")))
    else if path = "/err"
    then Response.make Status.not_found Headers.empty (Body.of_string "no")
    else Response.text "ok"
  in
  let app = MW.Etag.layer () inner in
  let show tag m path =
    let resp = app (etag_ctx m path) in
    Printf.printf
      "%s %s %s status=%d etag=%s\n"
      tag
      (Ax_types.Method.to_string m)
      path
      (status_code resp)
      (opt (rh resp "etag"))
  in
  show "get-ok" Method.Get "/ok";
  show "post-ok" Method.Post "/ok";
  show "get-stream" Method.Get "/stream";
  show "get-err" Method.Get "/err";
  [%expect
    {|
    get-ok GET /ok status=200 etag="08b05d07b5566bef"
    post-ok POST /ok status=200 etag=<none>
    get-stream GET /stream status=200 etag=<none>
    get-err GET /err status=404 etag=<none>
    |}]
;;

(* ---------- E4 QCheck properties ---------- *)

let%expect_test "rate_limit token conservation and header invariants" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"rate limit conservation"
       ~count:200
       (QCheck.list_size (QCheck.Gen.int_range 1 60) (QCheck.int_range 0 2000))
       (fun gaps ->
          let now = ref 0L in
          let cfg : MW.Rate_limit.config =
            { capacity = 5
            ; refill_per_sec = 3
            ; max_keys = 1000
            ; key = (fun _ -> "k")
            ; now_ms = (fun () -> !now)
            }
          in
          let limiter = MW.Rate_limit.layer ~config:cfg () in
          let app = limiter (fun _ -> Response.text "ok") in
          let ctx = rl_req ~xff:"k" () in
          let allows = ref 0
          and span = ref 0 in
          List.iter
            (fun g ->
               now := Int64.add !now (Int64.of_int g);
               span := !span + g;
               let resp = app ctx in
               match status_code resp with
               | 200 ->
                 incr allows;
                 (match rh resp "x-ratelimit-limit", rh resp "x-ratelimit-remaining" with
                  | Some "5", Some r ->
                    let ri = int_of_string r in
                    assert (ri >= 0 && ri < 5)
                  | _ -> assert false)
               | 429 ->
                 assert (rh resp "x-ratelimit-remaining" = Some "0");
                 (match rh resp "retry-after" with
                  | Some s -> assert (int_of_string s >= 1)
                  | None -> assert false)
               | _ -> assert false)
            gaps;
          (* consumed milli-tokens <= initial capacity + accrued refill *)
          assert (!allows * 1000 <= 5000 + (!span * 3));
          true));
  [%expect {| |}]
;;

let%expect_test "etag determinism and weak-comparison round-trip" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"etag properties" ~count:300 gen_bytes (fun s ->
       let app =
         MW.Etag.layer () (fun _ ->
           Response.make Status.ok Headers.empty (Body.of_string s))
       in
       let mk_inm v =
         etag_ctx Method.Get "/e" ~headers:(headers [ "if-none-match", v ])
       in
       let resp1 = app (etag_ctx Method.Get "/e") in
       (match rh resp1 "etag" with
        | Some et ->
          assert (String.length et = 18 && et.[0] = '"' && et.[17] = '"');
          (* deterministic: identical body -> identical tag *)
          let resp2 = app (etag_ctx Method.Get "/e") in
          assert (rh resp2 "etag" = Some et);
          (* emitted tag and weak-prefixed tag both yield 304 *)
          assert (status_code (app (mk_inm et)) = 304);
          assert (status_code (app (mk_inm ("W/" ^ et))) = 304);
          (* an unrelated well-formed tag never matches *)
          assert (status_code (app (mk_inm "\"deadbeefdeadbeef\"")) = 200)
        | None -> assert false);
       true));
  [%expect {| |}]
;;

(* ---------- Body_limit ---------- *)

let bl_req ?cl body =
  let hs =
    match cl with
    | Some v -> headers [ "content-length", v ]
    | None -> Headers.empty
  in
  mk_ctx Method.Post "/" "" hs (Body.of_string body) empty_params
;;

let%expect_test "body_limit content-length and body boundaries" =
  let app = MW.Body_limit.make 4 (fun _ -> Response.text "ok") in
  let show tag resp =
    Printf.printf "%s status=%d body=%S\n" tag (status_code resp) (resp_body resp)
  in
  show "empty" (app (bl_req ""));
  show "exact" (app (bl_req "1234"));
  show "over" (app (bl_req "12345"));
  show "cl-over-small-body" (app (bl_req ~cl:"999" "1"));
  show "cl-under-body-over" (app (bl_req ~cl:"2" "12345"));
  show "cl-nonnum" (app (bl_req ~cl:"abc" "1"));
  show "cl-negative" (app (bl_req ~cl:"-3" "1"));
  show "cl-ws-over" (app (bl_req ~cl:" 5 " "1"));
  show "cl-ws-ok" (app (bl_req ~cl:" 4 " "1234"));
  [%expect
    {|
    empty status=200 body="ok"
    exact status=200 body="ok"
    over status=413 body="Payload Too Large"
    cl-over-small-body status=413 body="Payload Too Large"
    cl-under-body-over status=413 body="Payload Too Large"
    cl-nonnum status=200 body="ok"
    cl-negative status=200 body="ok"
    cl-ws-over status=413 body="Payload Too Large"
    cl-ws-ok status=200 body="ok"
    |}]
;;

let%expect_test "body_limit rejects before handler and supports on_reject" =
  let calls = ref 0 in
  let inner _ctx =
    incr calls;
    Response.text "ok"
  in
  let app = MW.Body_limit.make 2 inner in
  ignore (app (bl_req "12"));
  ignore (app (bl_req ~cl:"99" "1"));
  ignore (app (bl_req "123"));
  Printf.printf "handler-calls=%d\n" !calls;
  let custom =
    MW.Body_limit.make
      ~on_reject:(fun _ ->
        Response.text ~status:Status.payload_too_large "custom-too-large")
      1
      inner
  in
  let resp = custom (bl_req "ab") in
  Printf.printf
    "custom status=%d body=%S calls=%d\n"
    (status_code resp)
    (resp_body resp)
    !calls;
  (try
     ignore (MW.Body_limit.make (-1) inner (bl_req ""));
     print_endline "neg: no error"
   with
   | Invalid_argument msg -> Printf.printf "neg: %s\n" msg);
  [%expect
    {|
    handler-calls=1
    custom status=413 body="custom-too-large" calls=1
    neg: Body_limit.make: max_bytes must be >= 0
    |}]
;;

(* ---------- Timeout ---------- *)

let%expect_test "timeout deadline, remaining, Timed_out, and slow return" =
  let now = ref 1000L in
  let clock () = !now in
  let show_deadline ctx =
    (match MW.Timeout.deadline_ms ctx with
     | Some d -> Printf.printf "deadline=%Ld\n" d
     | None -> print_endline "deadline=<none>");
    match MW.Timeout.remaining_ms ~now_ms:clock ctx with
    | Some r -> Printf.printf "remaining=%Ld\n" r
    | None -> print_endline "remaining=<none>"
  in
  let fast =
    MW.Timeout.make ~now_ms:clock 50 (fun ctx ->
      show_deadline ctx;
      Response.text "ok")
  in
  let ctx = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  let resp = fast ctx in
  Printf.printf "fast status=%d\n" (status_code resp);
  let raiser =
    MW.Timeout.make ~now_ms:clock 50 (fun ctx ->
      now := Int64.add !now 60L;
      MW.Timeout.check ~now_ms:clock ctx;
      Response.text "unreached")
  in
  let resp2 = raiser ctx in
  Printf.printf "raised status=%d body=%S\n" (status_code resp2) (resp_body resp2);
  let slow =
    MW.Timeout.make ~now_ms:clock 50 (fun _ctx ->
      now := Int64.add !now 60L;
      Response.text "ok")
  in
  let resp3 = slow ctx in
  Printf.printf "slow status=%d body=%S\n" (status_code resp3) (resp_body resp3);
  [%expect
    {|
    deadline=1050
    remaining=50
    fast status=200
    raised status=504 body="Gateway Timeout"
    slow status=504 body="Gateway Timeout"
    |}]
;;

let%expect_test "timeout nesting clamps to tighter deadline" =
  let now = ref 1000L in
  let clock () = !now in
  let mk budget inner =
    MW.Timeout.make ~now_ms:clock budget (fun ctx ->
      (match MW.Timeout.deadline_ms ctx with
       | Some d -> Printf.printf "deadline=%Ld\n" d
       | None -> print_endline "deadline=<none>");
      inner ctx)
  in
  let inner50 = mk 50 (fun _ -> Response.text "ok") in
  let outer1000 = MW.Timeout.make ~now_ms:clock 1000 inner50 in
  let ctx = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  ignore (outer1000 ctx);
  let inner1000 = mk 1000 (fun _ -> Response.text "ok") in
  let outer50 = MW.Timeout.make ~now_ms:clock 50 inner1000 in
  ignore (outer50 ctx);
  [%expect
    {|
    deadline=1050
    deadline=1050
    |}]
;;

let%expect_test "timeout custom on_reject and invalid budgets" =
  let now = ref 0L in
  let clock () = !now in
  let custom =
    MW.Timeout.make
      ~now_ms:clock
      ~on_reject:(fun _ -> Response.text "custom-timeout")
      10
      (fun _ctx ->
         now := 100L;
         Response.text "ok")
  in
  let ctx = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  let resp = custom ctx in
  Printf.printf "custom status=%d body=%S\n" (status_code resp) (resp_body resp);
  (try
     ignore (MW.Timeout.make ~now_ms:clock 0 (fun _ -> Response.text "ok") ctx);
     print_endline "zero: no error"
   with
   | Invalid_argument msg -> Printf.printf "zero: %s\n" msg);
  (try
     ignore (MW.Timeout.make ~now_ms:clock (-5) (fun _ -> Response.text "ok") ctx);
     print_endline "neg: no error"
   with
   | Invalid_argument msg -> Printf.printf "neg: %s\n" msg);
  [%expect
    {|
    custom status=200 body="custom-timeout"
    zero: Timeout.make: timeout_ms must be > 0
    neg: Timeout.make: timeout_ms must be > 0
    |}]
;;

let%expect_test "body_limit admits iff payload fits the limit" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"body limit boundary"
       ~count:200
       (QCheck.pair (QCheck.int_range 0 512) (QCheck.int_range 0 1024))
       (fun (limit, len) ->
          let app = MW.Body_limit.make limit (fun _ -> Response.text "ok") in
          let ctx =
            mk_ctx
              Method.Post
              "/"
              ""
              Headers.empty
              (Body.of_string (String.make len 'a'))
              empty_params
          in
          let code = status_code (app ctx) in
          assert (code = 200 = (len <= limit));
          assert (code = 413 = (len > limit));
          true));
  [%expect {| |}]
;;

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
  let w0 = (Gc.quick_stat ()).Gc.minor_words in
  for _ = 1 to 100 do
    ignore (App.handle app req)
  done;
  let w1 = (Gc.quick_stat ()).Gc.minor_words in
  Printf.printf "minor_words_delta=%d\n" (int_of_float (w1 -. w0));
  [%expect {| minor_words_delta=8824 |}]

(* ---------- Static.dir handler ---------- *)

let dir_ctx m path hdrs =
  mk_ctx m path "" (headers hdrs) Body.empty empty_params

let%expect_test "static.dir serves index, mime, head, 404, 405" =
  with_static_dir (fun dir ->
      let h = MW.Static.dir dir in
      let show m path hdrs =
        let resp = h (dir_ctx m path hdrs) in
        Printf.printf "%s %s -> %d ct=%s len=%s etag=%b ranges=%s body=%S\n"
          (Method.to_string m) path (status_code resp)
          (opt (rh resp "content-type"))
          (opt (rh resp "content-length"))
          (rh resp "etag" <> None)
          (opt (rh resp "accept-ranges"))
          (resp_body resp)
      in
      show Method.Get "/" [];
      show Method.Get "/app.js" [];
      show Method.Get "/style.css" [];
      show Method.Get "/data.json" [];
      show Method.Head "/app.js" [];
      show Method.Get "/missing.txt" [];
      show Method.Post "/app.js" []);
  [%expect {|
    GET / -> 200 ct=text/html; charset=utf-8 len=11 etag=true ranges=bytes body="<h1>hi</h1>"
    GET /app.js -> 200 ct=text/javascript; charset=utf-8 len=8 etag=true ranges=bytes body="let x=1;"
    GET /style.css -> 200 ct=text/css; charset=utf-8 len=6 etag=true ranges=bytes body="body{}"
    GET /data.json -> 200 ct=application/json len=7 etag=true ranges=bytes body="{\"a\":1}"
    HEAD /app.js -> 200 ct=text/javascript; charset=utf-8 len=8 etag=true ranges=bytes body=""
    GET /missing.txt -> 404 ct=text/plain len=<none> etag=false ranges=<none> body="404 Not Found"
    POST /app.js -> 405 ct=text/plain len=<none> etag=false ranges=<none> body="405 Method Not Allowed"
    |}]

let%expect_test "static.dir traversal airlock: dotdot, percent, nul, symlink" =
  with_static_dir (fun dir ->
      let h = MW.Static.dir dir in
      let show path =
        let resp = h (dir_ctx Method.Get path []) in
        Printf.printf "GET %s -> %d\n" path (status_code resp)
      in
      show "/../etc/passwd";
      show "/%2e%2e/secret";
      show "/%2E%2E%2fsecret";
      show "/%ZZ";
      show "/%2";
      show "/a\x00b";
      show "/escape";
      show "/sub/../../escape");
  [%expect {|
    GET /../etc/passwd -> 403
    GET /%2e%2e/secret -> 403
    GET /%2E%2E%2fsecret -> 403
    GET /%ZZ -> 400
    GET /%2 -> 400
    GET /a b -> 403
    GET /escape -> 403
    GET /sub/../../escape -> 403
    |}]

let%expect_test "static.dir etag 304, range 206/416, max_file_bytes 413" =
  with_static_dir (fun dir ->
      let h = MW.Static.dir dir in
      let resp = h (dir_ctx Method.Get "/app.js" []) in
      let etag = opt (rh resp "etag") in
      let etag_strong =
        String.length etag > 2 && etag.[0] = '"' && etag.[1] <> 'W'
      in
      let resp2 = h (dir_ctx Method.Get "/app.js" [ ("if-none-match", etag) ]) in
      Printf.printf "strong=%b first=%d second=%d\n" etag_strong
        (status_code resp) (status_code resp2);
      let r206 = h (dir_ctx Method.Get "/app.js" [ ("range", "bytes=0-4") ]) in
      Printf.printf "range206=%d cr=%s body=%S\n" (status_code r206)
        (opt (rh r206 "content-range")) (resp_body r206);
      let r416 = h (dir_ctx Method.Get "/app.js" [ ("range", "bytes=100-200") ]) in
      Printf.printf "range416=%d cr=%s\n" (status_code r416)
        (opt (rh r416 "content-range"));
      let small = MW.Static.dir dir ~max_file_bytes:4 in
      let r413 = small (dir_ctx Method.Get "/app.js" []) in
      Printf.printf "toolarge=%d\n" (status_code r413));
  [%expect {|
    strong=false first=200 second=304
    range206=206 cr=bytes 0-4/8 body="let x"
    range416=416 cr=bytes */8
    toolarge=413
    |}]

let gen_dir_bad_path =
  let toks = [ ".."; "\\"; "\x00"; "a/../b"; "..\\"; "../"; "%2e%2e"; "%zz" ] in
  QCheck.map
    (fun (i, s) -> "/" ^ List.nth toks (i mod List.length toks) ^ s)
    (QCheck.pair gen_natural gen_bytes)

let%expect_test "static.dir traversal never returns 200 (QCheck)" =
  with_static_dir (fun dir ->
      let h = MW.Static.dir dir in
      QCheck.Test.check_exn
        (QCheck.Test.make ~name:"static.dir traversal negative" ~count:200
           gen_dir_bad_path
           (fun path ->
             let resp = h (dir_ctx Method.Get path []) in
             assert (status_code resp <> 200);
             assert (status_code resp <> 206);
             assert (status_code resp <> 304);
             true)));
  [%expect {| |}]
