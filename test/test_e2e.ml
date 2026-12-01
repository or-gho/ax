open Ax

(* ---------- helpers ---------- *)

let hdrs l =
  match Headers.of_list l with
  | Ok h -> h
  | Error e -> failwith e
;;

let read_all fd =
  let buf = Bytes.create 4096 in
  let acc = Buffer.create 4096 in
  let rec loop () =
    match Unix.read fd buf 0 4096 with
    | 0 -> ()
    | n ->
      Buffer.add_subbytes acc buf 0 n;
      loop ()
    | exception Unix.Unix_error _ -> ()
  in
  loop ();
  Buffer.contents acc
;;

let build_app sink =
  let key = Context.create_key "principal" in
  let verify tok =
    if tok = "s3cret"
    then Ok ("user:" ^ tok)
    else Error (Response.make Status.unauthorized Headers.empty (Body.of_string "no"))
  in
  let app = App.create () in
  let app = App.use (Logger.make ~sink ()) app in
  let app = App.use (Cors.make ()) app in
  let app = App.use (Auth.bearer ~key ~verify) app in
  let app =
    App.get
      "/items/:id"
      (fun ctx ->
         let id =
           match Ax_extract.Params.string "id" ctx with
           | Ok s -> s
           | Error _ -> "?"
         in
         let count =
           match Ax_extract.Query.int "count" ctx with
           | Ok n -> n
           | Error _ -> -1
         in
         let who =
           match Context.get ctx key with
           | Some p -> p
           | None -> "anon"
         in
         Response.make
           Status.ok
           Headers.empty
           (Body.of_string (Printf.sprintf "id=%s count=%d who=%s" id count who)))
      app
  in
  let app =
    App.post
      "/echo"
      (fun ctx ->
         match Ax_extract.Json.json (fun s -> Ok s) ctx with
         | Ok s -> Response.make Status.ok Headers.empty (Body.of_string ("echo:" ^ s))
         | Error (Ax_extract.Extractor.Malformed_json _) ->
           Response.make Status.bad_request Headers.empty (Body.of_string "bad:malformed")
         | Error _ ->
           Response.make Status.bad_request Headers.empty (Body.of_string "bad:invalid"))
      app
  in
  app, key
;;

(* ---------- direct App.handle vertical slice ---------- *)

let%expect_test "open Ax: middleware + extractors + handle" =
  let logs = ref [] in
  let app, _key = build_app (fun s -> logs := s :: !logs) in
  let req =
    Request.make
      Method.Get
      (Request.Target.make "/items/42" ~query:"count=7")
      Version.Http11
      (hdrs [ "host", "x"; "authorization", "Bearer s3cret"; "origin", "http://a.com" ])
      Body.empty
  in
  let resp = App.handle app req in
  let body =
    match Body.take (Response.body resp) with
    | Some s -> s
    | None -> "?"
  in
  Printf.printf "status=%d body=%S\n" (Status.code (Response.status resp)) body;
  Printf.printf
    "log=%S\n"
    (match !logs with
     | [ l ] -> l
     | _ -> "none");
  (* CORS header attached to normal request *)
  Printf.printf
    "acao=%S\n"
    (match Headers.get (Response.headers resp) "access-control-allow-origin" with
     | Some v -> v
     | None -> "none");
  [%expect
    {|
    status=200 body="id=42 count=7 who=user:s3cret"
    log="GET /items/42?count=7 -> 200 (0.0ms)"
    acao="*"
    |}]
;;

let%expect_test "auth failure never reaches handler" =
  let logs = ref [] in
  let app, _ = build_app (fun s -> logs := s :: !logs) in
  let req =
    Request.make
      Method.Get
      (Request.Target.make "/items/1")
      Version.Http11
      (hdrs [ "host", "x" ])
      Body.empty
  in
  let resp = App.handle app req in
  Printf.printf "status=%d\n" (Status.code (Response.status resp));
  [%expect {| status=401 |}]
;;

let%expect_test "json body extraction" =
  let logs = ref [] in
  let app, _ = build_app (fun s -> logs := s :: !logs) in
  let req =
    Request.make
      Method.Post
      (Request.Target.make "/echo")
      Version.Http11
      (hdrs
         [ "host", "x"
         ; "authorization", "Bearer s3cret"
         ; "content-type", "application/json"
         ])
      (Body.of_string "{\"a\":1}")
  in
  let resp = App.handle app req in
  let body =
    match Body.take (Response.body resp) with
    | Some s -> s
    | None -> "?"
  in
  Printf.printf "status=%d body=%S\n" (Status.code (Response.status resp)) body;
  [%expect {| status=200 body="echo:{\"a\":1}" |}]
;;

(* ---------- real loopback TCP round-trip ---------- *)

let%expect_test "loopback tcp round-trip via Io" =
  let logs = ref [] in
  let app, _ = build_app (fun s -> logs := s :: !logs) in
  match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
  | Error e -> Printf.printf "listen error: %s\n" (Error.to_debug_string e)
  | Ok lst ->
    let port = Ax_io.Listener.port lst in
    let server =
      Thread.create
        (fun () ->
           match Ax_io.Listener.accept lst with
           | Error _ -> Ax_io.Listener.close lst
           | Ok fd ->
             let conn = Ax_io.Connection.create ~limits:Ax_http1.Limits.default app in
             let buf = Bytes.create 4096 in
             let rec loop () =
               match Unix.read fd buf 0 4096 with
               | 0 -> Unix.close fd
               | n ->
                 Ax_io.Connection.feed conn buf ~off:0 ~len:n;
                 let out = Bytes.create 65536 in
                 let rec drain () =
                   if Ax_io.Connection.readable conn > 0
                   then (
                     let k =
                       Ax_io.Connection.read_out conn out ~off:0 ~len:(Bytes.length out)
                     in
                     ignore (Unix.write fd out 0 k);
                     drain ())
                 in
                 drain ();
                 if Ax_io.Connection.state conn <> Ax_io.Connection.Closed
                 then loop ()
                 else Unix.close fd;
                 Ax_io.Listener.close lst
             in
             loop ())
        ()
    in
    let cfd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.connect cfd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
    let req =
      "GET /items/7?count=2 HTTP/1.1\r\nHost: localhost\r\n"
      ^ "Authorization: Bearer s3cret\r\nConnection: close\r\n\r\n"
    in
    ignore (Unix.write cfd (Bytes.of_string req) 0 (String.length req));
    let resp = read_all cfd in
    Unix.close cfd;
    Thread.join server;
    let status = String.sub resp 0 12 in
    let body =
      try
        let i = String.rindex resp '\n' in
        String.trim (String.sub resp (i + 1) (String.length resp - i - 1))
      with
      | _ -> "?"
    in
    Printf.printf "status=%S body=%S\n" status body;
    [%expect {| status="HTTP/1.1 200" body="id=7 count=2 who=user:s3cret" |}]
;;
