open Ax_types

let%expect_test _ =
  print_endline (Format.asprintf "%a" Method.pp Method.Get);
  print_endline (Method.to_debug_string (Method.Custom "PURGE"));
  print_endline (Format.asprintf "%a" Status.pp Status.ok);
  print_endline (Status.to_debug_string Status.not_found);
  let headers =
    match Headers.of_list [ "Content-Type", "application/json"; "x-trace", "abc" ] with
    | Ok h -> h
    | Error e -> failwith e
  in
  print_endline (Headers.to_debug_string headers);
  print_endline (Headers.to_debug_string Headers.empty);
  let target = Request.Target.make "/users" ~query:"id=1" in
  let req = Request.make Method.Get target Version.Http11 headers Body.empty in
  print_endline (Request.to_debug_string req);
  let resp = Response.make Status.ok headers Body.empty in
  print_endline (Response.to_debug_string resp);
  print_endline
    (Error.to_debug_string (Error.Body_too_large { limit = 10; declared = Some 20 }));
  [%expect
    {|
    GET
    Method.Custom "PURGE"
    200 OK
    Status.make 404 "Not Found"
    Headers.of_list [("Content-Type", "application/json"); ("x-trace", "abc")]
    Headers.of_list []
    Request.make Method.GET Target.make "/users" "id=1" Version.Http11 Headers.of_list [("Content-Type", "application/json"); ("x-trace", "abc")] Body.of_string (len=0)
    Response.make ~version:Version.Http11 Status.make 200 "OK" Headers.of_list [("Content-Type", "application/json"); ("x-trace", "abc")] Body.of_string (len=0)
    Body_too_large { limit = 10; declared = 20 }
    |}]
;;

let%expect_test _ =
  let h =
    match Headers.of_list [ "X-Custom-Header", "value" ] with
    | Ok h -> h
    | Error e -> failwith e
  in
  print_endline (string_of_bool (Headers.get h "x-custom-header" = Some "value"));
  print_endline (string_of_bool (Headers.get h "X-CUSTOM-HEADER" = Some "value"));
  print_endline (string_of_bool (Headers.mem h "X-CuStOm-HeAdEr"));
  print_endline (string_of_int (Headers.length h));
  [%expect
    {|
    true
    true
    true
    1
    |}]
;;

let%expect_test _ =
  print_endline (string_of_int (Status.code Status.ok));
  print_endline (Status.reason Status.ok);
  List.iter
    (fun n ->
       print_endline
         (Printf.sprintf
            "%d -> %s"
            n
            (match Status.of_int n with
             | Some s -> string_of_int (Status.to_int s)
             | None -> "none")))
    [ 99; 100; 599; 600 ];
  [%expect
    {|
    200
    OK
    99 -> none
    100 -> 100
    599 -> 599
    600 -> none
    |}]
;;

let token_chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~"

let token_char =
  QCheck.map
    (fun i -> token_chars.[i])
    (QCheck.int_range 0 (String.length token_chars - 1))
;;

let token_string =
  QCheck.map
    (fun cs ->
       match cs with
       | [] -> "A"
       | _ -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list token_char)
;;

let%expect_test _ =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"status_of_int_bounds" QCheck.int (fun n ->
       match Status.of_int n with
       | Some s -> n >= 100 && n <= 599 && Status.to_int s = n
       | None -> n < 100 || n > 599));
  [%expect {||}]
;;

let%expect_test _ =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"method_string_roundtrip" token_string (fun s ->
       Method.to_string (Method.of_string s) = s));
  [%expect {||}]
;;

let%expect_test _ =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"headers_case_insensitive"
       (QCheck.map (fun s -> s, s) token_string)
       (fun (name, value) ->
          match Headers.of_list [ name, value ] with
          | Ok h ->
            Headers.get h name = Some value
            && Headers.get h (String.uppercase_ascii name) = Some value
            && Headers.get h (String.lowercase_ascii name) = Some value
          | Error _ -> false));
  [%expect {||}]
;;

(* ---------- response builders ---------- *)

let show_hdr resp name =
  match Headers.get (Response.headers resp) name with
  | Some s -> s
  | None -> "<none>"
;;

let show_body resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"
;;

let%expect_test "response builders: text/html/json/redirect" =
  let t = Response.text "hi" in
  Printf.printf
    "text: %d ct=%S body=%S\n"
    (Status.code (Response.status t))
    (show_hdr t "content-type")
    (show_body t);
  let t = Response.text ~status:Status.bad_request "bad" in
  Printf.printf
    "text400: %d ct=%S\n"
    (Status.code (Response.status t))
    (show_hdr t "content-type");
  let custom =
    match Headers.of_list [ "content-type", "application/vnd.custom" ] with
    | Ok h -> h
    | Error e -> failwith e
  in
  let t = Response.json ~headers:custom "{}" in
  Printf.printf
    "json-custom-ct: ct=%S body=%S\n"
    (show_hdr t "content-type")
    (show_body t);
  let t = Response.html "<p>x</p>" in
  Printf.printf "html: ct=%S\n" (show_hdr t "content-type");
  let t = Response.redirect "/login" in
  Printf.printf
    "redir: %d loc=%S body=%S\n"
    (Status.code (Response.status t))
    (show_hdr t "location")
    (show_body t);
  let moved =
    match Status.make 301 "Moved Permanently" with
    | Some s -> s
    | None -> Status.found
  in
  let t = Response.redirect ~status:moved "/old" in
  Printf.printf
    "redir301: %d loc=%S\n"
    (Status.code (Response.status t))
    (show_hdr t "location");
  let t = Response.with_header "x-request-id" "abc" (Response.text "hi") in
  Printf.printf
    "with_header: rid=%S ct=%S\n"
    (show_hdr t "x-request-id")
    (show_hdr t "content-type");
  let t = Response.with_status Status.created (Response.text "hi") in
  Printf.printf "with_status: %d\n" (Status.code (Response.status t));
  (try
     ignore (Response.with_header "bad name" "v" (Response.text "x"));
     print_endline "with_header-invalid: no raise"
   with
   | Invalid_argument _ -> print_endline "with_header-invalid: invalid_arg");
  [%expect
    {|
    text: 200 ct="text/plain; charset=utf-8" body="hi"
    text400: 400 ct="text/plain; charset=utf-8"
    json-custom-ct: ct="application/vnd.custom" body="{}"
    html: ct="text/html; charset=utf-8"
    redir: 302 loc="/login" body=""
    redir301: 301 loc="/old"
    with_header: rid="abc" ct="text/plain; charset=utf-8"
    with_status: 201
    with_header-invalid: invalid_arg
    |}]
;;

let%expect_test "redirect status range property" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"redirect status range"
       (QCheck.pair
          (QCheck.map
             (fun i -> 300 + (i land 0x63))
             (QCheck.map (fun i -> i land max_int) QCheck.int))
          (QCheck.map
             (fun i -> "/r" ^ string_of_int (i land 0xFFFF))
             (QCheck.map (fun i -> i land max_int) QCheck.int)))
       (fun (code, loc) ->
          let status =
            match Status.make code "R" with
            | Some s -> s
            | None -> Status.found
          in
          let resp = Response.redirect ~status loc in
          Status.code (Response.status resp) = code
          && show_hdr resp "location" = loc
          && show_body resp = ""));
  [%expect {||}]
;;

let%expect_test "content-type preservation and with_header round-trip" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"builder headers"
       (QCheck.pair
          (QCheck.map
             (fun i -> 200 + (i land 0x63))
             (QCheck.map (fun i -> i land max_int) QCheck.int))
          (QCheck.map (fun i -> i land max_int) QCheck.int))
       (fun (code, i) ->
          let ct = "application/x-test-" ^ string_of_int (i land 0xFFFF) in
          let h =
            match Headers.of_list [ "content-type", ct ] with
            | Ok h -> h
            | Error _ -> Headers.empty
          in
          let status =
            match Status.make code "S" with
            | Some s -> s
            | None -> Status.ok
          in
          let resp = Response.json ~status ~headers:h "{}" in
          show_hdr resp "content-type" = ct
          && Status.code (Response.status resp) = code
          && show_body resp = "{}"));
  [%expect {||}]
;;

(* ---------- Headers.append (paired airlock with middleware/cors) ---------- *)

let hdr_fields h = Headers.fold (fun acc n v -> (n, v) :: acc) [] h |> List.rev

let gen_headers =
  QCheck.map
    (fun pairs ->
       match Headers.of_list pairs with
       | Ok h -> h
       | Error _ -> assert false)
    (QCheck.list_size (QCheck.Gen.int_range 0 6) (QCheck.pair token_string token_string))
;;

let%expect_test "headers append snapshot: order and get precedence" =
  let a = Headers.of_list_exn [ "x-a", "1"; "x-b", "2" ] in
  let b = Headers.of_list_exn [ "x-a", "3"; "x-c", "4" ] in
  let merged = Headers.append a b in
  print_endline (Headers.to_debug_string merged);
  print_endline (string_of_bool (Headers.get merged "x-a" = Some "1"));
  print_endline (string_of_bool (Headers.get_all merged "x-a" = [ "1"; "3" ]));
  [%expect
    {|
    Headers.of_list [("x-a", "1"); ("x-b", "2"); ("x-a", "3"); ("x-c", "4")]
    true
    true
    |}]
;;

let%expect_test "headers append preserves order and get precedence" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"headers append"
       ~count:300
       (QCheck.pair gen_headers gen_headers)
       (fun (a, b) ->
          let merged = Headers.append a b in
          let fa = hdr_fields a
          and fb = hdr_fields b in
          hdr_fields merged = fa @ fb
          && List.for_all
               (fun (n, _) ->
                  Headers.get merged n
                  =
                  match Headers.get a n with
                  | Some _ as r -> r
                  | None -> Headers.get b n)
               (fa @ fb)));
  [%expect {||}]
;;

(* ---------- Cookie ---------- *)

let show_cookie = function
  | Ok c -> Cookie.to_set_cookie_header c
  | Error e -> "ERR:" ^ e
;;

let%expect_test "cookie builders: make/session/clearing/same_site" =
  let p s = Printf.printf "%s\n" s in
  p ("make bare: " ^ show_cookie (Cookie.make "sid" "abc"));
  p
    ("make full: "
     ^ show_cookie
         (Cookie.make
            ~path:"/app"
            ~domain:"ex.com"
            ~max_age:3600
            ~secure:true
            ~http_only:true
            ~same_site:Cookie.Strict
            "sid"
            "abc"));
  p ("make max_age 0: " ^ show_cookie (Cookie.make ~max_age:0 "n" "v"));
  p ("make max_age neg: " ^ show_cookie (Cookie.make ~max_age:(-1) "n" "v"));
  p ("session: " ^ Cookie.to_set_cookie_header (Cookie.session "sid" "tok"));
  p
    ("session secure None: "
     ^ Cookie.to_set_cookie_header
         (Cookie.session ~secure:true ~same_site:Cookie.None_ "sid" "tok"));
  p
    ("session path+samesite: "
     ^ Cookie.to_set_cookie_header
         (Cookie.session ~path:"/x" ~same_site:Cookie.Strict "s" "v"));
  p ("clearing: " ^ Cookie.to_set_cookie_header (Cookie.clearing "sid"));
  p ("clearing path: " ^ Cookie.to_set_cookie_header (Cookie.clearing ~path:"/app" "sid"));
  p ("make_exn ok: " ^ Cookie.to_set_cookie_header (Cookie.make_exn "n" "v"));
  p ("none insecure: " ^ show_cookie (Cookie.make ~same_site:Cookie.None_ "n" "v"));
  p ("bad name space: " ^ show_cookie (Cookie.make "bad name" "v"));
  p ("bad name empty: " ^ show_cookie (Cookie.make "" "v"));
  p ("bad name sep: " ^ show_cookie (Cookie.make "a;b" "v"));
  p ("bad value semi: " ^ show_cookie (Cookie.make "n" "a;b"));
  p ("bad value crlf: " ^ show_cookie (Cookie.make "n" "a\rb\nc"));
  p ("bad path semi: " ^ show_cookie (Cookie.make ~path:"/a;b" "n" "v"));
  p ("bad domain ctl: " ^ show_cookie (Cookie.make ~domain:"a\x7fb" "n" "v"));
  p
    (Printf.sprintf
       "accessors: %s=%s"
       (Cookie.name (Cookie.session "u" "v"))
       (Cookie.value (Cookie.session "u" "v")));
  [%expect
    {|
    make bare: sid=abc
    make full: sid=abc; Path=/app; Domain=ex.com; Max-Age=3600; Secure; HttpOnly; SameSite=Strict
    make max_age 0: n=v; Max-Age=0
    make max_age neg: n=v; Max-Age=-1
    session: sid=tok; Path=/; HttpOnly; SameSite=Lax
    session secure None: sid=tok; Path=/; Secure; HttpOnly; SameSite=None
    session path+samesite: s=v; Path=/x; HttpOnly; SameSite=Strict
    clearing: sid=; Path=/; Max-Age=0
    clearing path: sid=; Path=/app; Max-Age=0
    make_exn ok: n=v
    none insecure: ERR:SameSite=None requires Secure
    bad name space: ERR:invalid cookie name "bad name"
    bad name empty: ERR:invalid cookie name ""
    bad name sep: ERR:invalid cookie name "a;b"
    bad value semi: ERR:invalid cookie value "a;b"
    bad value crlf: ERR:invalid cookie value "a\rb\nc"
    bad path semi: ERR:invalid cookie path "/a;b"
    bad domain ctl: ERR:invalid cookie domain "a\127b"
    accessors: u=v
    |}]
;;

let%expect_test "response with_cookie/clear_cookie keeps every set-cookie" =
  let c1 = Cookie.session "a" "1" in
  let c2 = Cookie.session ~max_age:60 "b" "2" in
  let resp =
    Response.text "ok"
    |> Response.with_cookie c1
    |> Response.with_cookie c2
    |> Response.clear_cookie "old"
  in
  let sc = Headers.get_all (Response.headers resp) "set-cookie" in
  List.iter (fun s -> Printf.printf "set-cookie: %s\n" s) sc;
  Printf.printf "count=%d ct=%s\n" (List.length sc) (show_hdr resp "content-type");
  [%expect
    {|
    set-cookie: a=1; Path=/; HttpOnly; SameSite=Lax
    set-cookie: b=2; Path=/; Max-Age=60; HttpOnly; SameSite=Lax
    set-cookie: old=; Path=/; Max-Age=0
    count=3 ct=text/plain; charset=utf-8
    |}]
;;

(* ---------- Cookie QCheck properties ---------- *)

let cookie_name_chars =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789!#$%&'*+-.^_`|~"
;;

let gen_cookie_name =
  QCheck.map
    (fun cs ->
       match cs with
       | [] -> "n"
       | _ -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list
       (QCheck.map
          (fun i -> cookie_name_chars.[i])
          (QCheck.int_range 0 (String.length cookie_name_chars - 1))))
;;

(* Printable ASCII excluding CTLs, DEL, space, '%', and ';' so generated
   values survive Cookie.make, Headers validation, and Set-Cookie parsing. *)
let cookie_value_chars =
  "!\"#$&'()*+,-./0123456789:<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~"
;;

let gen_cookie_value =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list
       (QCheck.map
          (fun i -> cookie_value_chars.[i])
          (QCheck.int_range 0 (String.length cookie_value_chars - 1))))
;;

let gen_nat = QCheck.map (fun i -> i land max_int) QCheck.int

let check_cookie_wire_safe (name, value) =
  match Cookie.make name value with
  | Error _ -> false
  | Ok c ->
    let h = Cookie.to_set_cookie_header c in
    String.length h >= String.length name + 1
    && String.sub h 0 (String.length name) = name
    && h.[String.length name] = '='
    && not (String.exists (fun ch -> ch = '\r' || ch = '\n' || ch = '\x00') h)
;;

let bad_cookie_chars = [ '\r'; '\n'; '\x00'; ';' ]

let gen_adversarial_cookie =
  QCheck.map
    (fun ((which, base), c) -> which mod 3, String.make 1 c ^ base)
    (QCheck.pair
       (QCheck.pair gen_nat gen_cookie_value)
       (QCheck.map (fun i -> List.nth bad_cookie_chars (i mod 4)) gen_nat))
;;

let check_cookie_adversarial (which, bad) =
  let r =
    match which with
    | 0 -> Cookie.make "n" bad
    | 1 -> Cookie.make ~path:bad "n" "v"
    | _ -> Cookie.make ~domain:bad "n" "v"
  in
  (match r with
   | Error _ -> true
   | Ok _ -> false)
  &&
  match Cookie.make ~same_site:Cookie.None_ "n" "v" with
  | Error _ -> true
  | Ok _ -> false
;;

let%expect_test "cookie wire safety and adversarial rejection" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"cookie wire safe"
       (QCheck.pair gen_cookie_name gen_cookie_value)
       check_cookie_wire_safe);
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"cookie adversarial"
       gen_adversarial_cookie
       check_cookie_adversarial);
  [%expect {||}]
;;

(* ---------- streaming bodies and SSE ---------- *)

let%expect_test "Body.of_stream/of_seq single-consumer take_stream" =
  let pulls = ref [ "a"; "bc"; "def" ] in
  let body =
    Body.of_stream (fun () ->
      match !pulls with
      | [] -> Ok None
      | h :: t ->
        pulls := t;
        Ok (Some h))
  in
  print_endline (string_of_bool (Body.is_stream body));
  print_endline (string_of_int (Body.length body));
  print_endline (Printf.sprintf "%S" (Body.contents body));
  print_endline (string_of_bool (Body.is_empty body));
  print_endline
    (match Body.take body with
     | Some _ -> "take-some"
     | None -> "take-none");
  (match Body.take_stream body with
   | Ok pull ->
     let chunks =
       List.init 5 (fun _ -> pull ())
       |> List.map (function
         | Ok (Some s) -> "Some " ^ s
         | Ok None -> "None"
         | Error e -> "Err " ^ e)
       |> String.concat ";"
     in
     Printf.printf "chunks=%s\n" chunks;
     (match Body.take_stream body with
      | Error `Already_taken -> print_endline "second=Already_taken"
      | _ -> print_endline "second=unexpected")
   | Error _ -> print_endline "first=unexpected");
  let seq_body = Body.of_seq (List.to_seq [ "x"; "yz" ]) in
  (match Body.take_stream seq_body with
   | Ok pull ->
     print_endline
       (match pull (), pull (), pull () with
        | Ok (Some "x"), Ok (Some "yz"), Ok None -> "seq-eof-ok"
        | _ -> "seq-bad")
   | Error _ -> print_endline "seq=unexpected");
  (match Body.take_stream Body.empty with
   | Error `Empty -> print_endline "empty=Empty"
   | _ -> print_endline "empty=unexpected");
  (match Body.take_stream (Body.of_string "fixed") with
   | Error `Not_a_stream -> print_endline "fixed=Not_a_stream"
   | _ -> print_endline "fixed=unexpected");
  [%expect
    {|
    true
    0
    ""
    false
    take-none
    chunks=Some a;Some bc;Some def;None;None
    second=Already_taken
    seq-eof-ok
    empty=Empty
    fixed=Not_a_stream
    |}]
;;

let%expect_test "Sse.format single and multi-line events" =
  let ev1 = Sse.event ~event:"tick" ~id:"7" ~retry_ms:250 "hello" in
  print_string (Sse.format ev1);
  let ev2 = Sse.event "line1\r\nline2\nline3" in
  print_string (Sse.format ev2);
  print_string (Sse.format (Sse.event ""));
  [%expect
    {|
    event: tick
    id: 7
    retry: 250
    data: hello

    data: line1
    data: line2
    data: line3

    data: 

    |}]
;;

let%expect_test "Sse.event rejects field injection and bad retry" =
  let try_event f =
    try
      ignore (f ());
      "accepted"
    with
    | Invalid_argument _ -> "rejected"
  in
  Printf.printf
    "id-crlf=%s event-nl=%s retry=%s\n"
    (try_event (fun () -> Sse.event ~id:"a\r\nb" "x"))
    (try_event (fun () -> Sse.event ~event:"e\nf" "x"))
    (try_event (fun () -> Sse.event ~retry_ms:(-1) "x"));
  [%expect {|id-crlf=rejected event-nl=rejected retry=rejected|}]
;;

let%expect_test "Response.sse and Response.stream builders" =
  let sse = Response.sse (List.to_seq [ Sse.event "one"; Sse.event ~id:"9" "two" ]) in
  let h = Response.headers sse in
  Printf.printf
    "ct=%s cc=%s xab=%s stream=%b\n"
    (match Headers.get h "content-type" with
     | Some s -> s
     | None -> "<none>")
    (match Headers.get h "cache-control" with
     | Some s -> s
     | None -> "<none>")
    (match Headers.get h "x-accel-buffering" with
     | Some s -> s
     | None -> "<none>")
    (Body.is_stream (Response.body sse));
  let custom =
    Response.sse ~headers:(Headers.of_list_exn [ "cache-control", "max-age=5" ]) Seq.empty
  in
  Printf.printf
    "override=%s\n"
    (match Headers.get (Response.headers custom) "cache-control" with
     | Some s -> s
     | None -> "<none>");
  let st = Response.stream ~content_type:"text/event-stream" (fun () -> None) in
  Printf.printf
    "stream-ct=%s\n"
    (match Headers.get (Response.headers st) "content-type" with
     | Some s -> s
     | None -> "<none>");
  [%expect
    {|
    ct=text/event-stream; charset=utf-8 cc=no-cache xab=no stream=true
    override=max-age=5
    stream-ct=text/event-stream
    |}]
;;

(* ---------- QCheck: SSE frame safety ---------- *)

let gen_sse_data =
  QCheck.map
    (fun n ->
       let len = n mod 200 in
       String.init len (fun i ->
         let c = ((i * 31) + n) mod 256 in
         Char.chr (if c = 0 then 32 else c)))
    (QCheck.int_range 0 200)
;;

let check_sse_frame_safe data =
  let frame = Sse.format (Sse.event data) in
  (* Frame ends with a blank line: last two split elements are empty. *)
  let lines = String.split_on_char (Char.chr 10) frame in
  let n = List.length lines in
  assert (n >= 2 && List.nth lines (n - 1) = "" && List.nth lines (n - 2) = "");
  let rec all_data_fields acc = function
    | [] -> acc
    | l :: tl ->
      let is_data = String.length l >= 6 && String.sub l 0 6 = "data: " in
      all_data_fields (acc && is_data) tl
  in
  (* Drop the two trailing empty elements; every remaining line is a field. *)
  let rec take k l =
    if k = 0
    then []
    else (
      match l with
      | [] -> []
      | x :: t -> x :: take (k - 1) t)
  in
  all_data_fields true (take (n - 2) lines)
;;

let check_sse_field_rejected s =
  let bad =
    String.exists (fun c -> c = Char.chr 13 || c = Char.chr 10 || c = Char.chr 0) s
  in
  let raised =
    try
      ignore (Sse.event ~id:s "x");
      false
    with
    | Invalid_argument _ -> true
  in
  raised = bad
;;

let%expect_test "SSE frame safety properties" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"sse data lines are data fields"
       ~count:200
       gen_sse_data
       check_sse_frame_safe);
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"sse id injection rejected iff bad chars"
       ~count:200
       gen_sse_data
       check_sse_field_rejected);
  [%expect {||}]
;;

let%expect_test "fresh empty response bodies are independent" =
  let r1 = Response.text "" in
  let r2 = Response.text "" in
  let r3 = Response.redirect "/next" in
  let first = Body.take (Response.body r1) in
  let second = Body.take (Response.body r2) in
  let third = Body.take (Response.body r3) in
  let show = function
    | Some s -> Printf.sprintf "%S" s
    | None -> "None"
  in
  Printf.printf "first=%s second=%s third=%s\n" (show first) (show second) (show third);
  [%expect {| first="" second="" third="" |}]
;;

(* ---------- Sse.Parser ---------- *)

let%expect_test "Sse.Parser handles fields, comments, and line endings" =
  let p = Sse.Parser.create () in
  let stream =
    ": comment\n\
     event: tick\n\
     data: one\n\
     data: two\n\
     id: 42\n\
     retry: 1500\n\n\
     : another\n\
     data: only\r\n\
     \r\n\
     data: cr-only\revent: e2\r\r"
  in
  let evs = Sse.Parser.feed p stream in
  let flush_evs = Sse.Parser.flush p in
  List.iter (fun ev -> Printf.printf "%s\n" (Sse.to_debug_string ev)) (evs @ flush_evs);
  [%expect
    {|
    Sse.event ~data:"one\ntwo" ~event:Some "tick" ~id:Some "42" ~retry_ms:1500
    Sse.event ~data:"only" ~event:None ~id:None ~retry_ms:None
    Sse.event ~data:"cr-only" ~event:Some "e2" ~id:None ~retry_ms:None
    |}]
;;

let%expect_test "Sse.Parser carries partial frames across feeds" =
  let p = Sse.Parser.create () in
  let s = "event: split\ndata: par" in
  let a = Sse.Parser.feed p (String.sub s 0 10) in
  let b = Sse.Parser.feed p (String.sub s 10 (String.length s - 10) ^ "tial\n\nda") in
  let c = Sse.Parser.feed p "ta: done\n\n" in
  let d = Sse.Parser.flush p in
  Printf.printf
    "a=%d b=%d c=%d d=%d\n"
    (List.length a)
    (List.length b)
    (List.length c)
    (List.length d);
  List.iter (fun ev -> print_endline (Sse.to_debug_string ev)) (a @ b @ c @ d);
  [%expect
    {|
    a=0 b=1 c=1 d=0
    Sse.event ~data:"partial" ~event:Some "split" ~id:None ~retry_ms:None
    Sse.event ~data:"done" ~event:None ~id:None ~retry_ms:None
    |}]
;;

let%expect_test "Sse.Parser ignores empty blocks, bad retry, NUL id, unknown fields" =
  let p = Sse.Parser.create () in
  let stream =
    "event: orphan\n\n\
     retry: abc\n\
     data: x\n\n\
     retry: -5\n\
     data: y\n\n\
     id: bad\x00id\n\
     data: z\n\n\
     foo: bar\n\
     data: w\n\n"
  in
  let evs = Sse.Parser.feed p stream @ Sse.Parser.flush p in
  List.iter (fun ev -> print_endline (Sse.to_debug_string ev)) evs;
  [%expect
    {|
    Sse.event ~data:"x" ~event:None ~id:None ~retry_ms:None
    Sse.event ~data:"y" ~event:None ~id:None ~retry_ms:None
    Sse.event ~data:"z" ~event:None ~id:None ~retry_ms:None
    Sse.event ~data:"w" ~event:None ~id:None ~retry_ms:None
    |}]
;;

(* ---------- QCheck: Sse.Parser round-trip ---------- *)

let gen_sse_text =
  QCheck.map
    (fun cs -> String.init (List.length cs) (fun i -> Char.chr (List.nth cs i)))
    (QCheck.list_size (QCheck.Gen.int_range 0 8) (QCheck.int_range 32 126))
;;

let gen_sse_event =
  QCheck.map
    (fun ((data, ev), (id, rt)) -> Sse.event ?event:ev ?id ?retry_ms:rt data)
    (QCheck.pair
       (QCheck.pair gen_sse_text (QCheck.option gen_sse_text))
       (QCheck.pair
          (QCheck.option gen_sse_text)
          (QCheck.option (QCheck.int_range 0 60_000))))
;;

let gen_sse_events = QCheck.list_size (QCheck.Gen.int_range 0 6) gen_sse_event

let split_wire wire sizes =
  let rec go off acc = function
    | [] -> List.rev (String.sub wire off (String.length wire - off) :: acc)
    | n :: tl ->
      let take = min n (String.length wire - off) in
      if take <= 0
      then go off acc tl
      else go (off + take) (String.sub wire off take :: acc) tl
  in
  go 0 [] sizes
;;

let gen_sse_split = QCheck.list_size (QCheck.Gen.int_range 0 12) (QCheck.int_range 1 9)

let check_sse_parse_roundtrip (events, sizes) =
  let wire = String.concat "" (List.map Sse.format events) in
  let p = Sse.Parser.create () in
  let chunks = split_wire wire sizes in
  let parsed =
    List.fold_left (fun acc c -> acc @ Sse.Parser.feed p c) [] chunks @ Sse.Parser.flush p
  in
  parsed = events
;;

let%expect_test "Sse.Parser format->feed round-trips arbitrary events" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"sse parser round-trip"
       ~count:300
       (QCheck.pair gen_sse_events gen_sse_split)
       check_sse_parse_roundtrip);
  [%expect {| |}]
;;

(* ---------- Request target query splitting (F25) ---------- *)

let%expect_test "Request.get splits inline ?query into target path+query" =
  let req = Request.get "/items?q=rice&limit=10" in
  let t = Request.target req in
  Printf.printf "path=%S query=%S\n" (Request.Target.path t) (Request.Target.query t);
  let req2 = Request.get "/items" ~query:"q=rice&limit=10" in
  let t2 = Request.target req2 in
  Printf.printf
    "explicit path=%S query=%S\n"
    (Request.Target.path t2)
    (Request.Target.query t2);
  let req3 = Request.post ~body:(Body.of_string "x") "/receipt/INV-1?format=a4" in
  let t3 = Request.target req3 in
  Printf.printf
    "post path=%S query=%S\n"
    (Request.Target.path t3)
    (Request.Target.query t3);
  [%expect
    {|
    path="/items" query="q=rice&limit=10"
    explicit path="/items" query="q=rice&limit=10"
    post path="/receipt/INV-1" query="format=a4"
    |}]
;;

let gen_target_input =
  QCheck.pair (QCheck.map (fun s -> "/" ^ s) QCheck.string) (QCheck.option QCheck.string)
;;

let check_target_split (path, query) =
  let t =
    match query with
    | Some q -> Request.Target.make ~query:q path
    | None -> Request.Target.make path
  in
  let p = Request.Target.path t
  and q = Request.Target.query t in
  (match query with
   | Some expected -> p = path && q = expected
   | None ->
     (match String.index_opt path (Char.chr 63) with
      | Some i ->
        p = String.sub path 0 i && q = String.sub path (i + 1) (String.length path - i - 1)
      | None -> p = path && q = ""))
  && String.length p > 0
  && p.[0] = Char.chr 47
;;

let%expect_test "Request.Target query split round-trips arbitrary inputs" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"request target split"
       ~count:500
       gen_target_input
       check_target_split);
  [%expect {||}]
;;
