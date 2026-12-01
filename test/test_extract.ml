open Ax_core
open Ax_types

(* ---------- helpers ---------- *)

let headers l =
  match Headers.of_list l with
  | Ok h -> h
  | Error e -> failwith e
;;

let rparams l =
  match Ax_router.Params.of_list l with
  | Ok p -> p
  | Error e -> failwith e
;;

let mk_ctx m path query req_headers body rp =
  let req =
    Request.make m (Request.Target.make path ~query) Version.Http11 req_headers body
  in
  Context.create req rp
;;

let get_ctx path query rp = mk_ctx Method.Get path query Headers.empty Body.empty rp

let err_str = function
  | Ax_extract.Extractor.Missing_field { source; name } ->
    Printf.sprintf "Missing_field(%s,%s)" source name
  | Ax_extract.Extractor.Invalid_format { source; name; expected; raw } ->
    Printf.sprintf "Invalid_format(%s,%s,%s,%S)" source name expected raw
  | Ax_extract.Extractor.Body_too_large { max_bytes; actual_bytes } ->
    Printf.sprintf "Body_too_large(%d>%d)" actual_bytes max_bytes
  | Ax_extract.Extractor.Malformed_json m -> Printf.sprintf "Malformed_json(%S)" m
  | Ax_extract.Extractor.Body_consumed { source } ->
    Printf.sprintf "Body_consumed(%s)" source
;;

let show f r =
  match r with
  | Ok v -> Printf.sprintf "Ok(%s)" (f v)
  | Error e -> Printf.sprintf "Error(%s)" (err_str e)
;;

let show_int = show string_of_int
let show_str = show (fun s -> s)

let show_opt f =
  show (function
    | Some v -> "Some " ^ f v
    | None -> "None")
;;

let show_opt_str = show_opt (fun s -> s)
let show_opt_int = show_opt string_of_int

(* ---------- snapshot tests ---------- *)

let%expect_test "params extraction: int, string, opt, uuid" =
  let ctx =
    get_ctx
      "/users/42"
      ""
      (rparams [ "id", "42"; "uid", "123e4567-e89b-12d3-a456-426614174000" ])
  in
  Printf.printf "int id: %s\n" (show_int (Ax_extract.Params.int "id" ctx));
  Printf.printf "int missing: %s\n" (show_int (Ax_extract.Params.int "nope" ctx));
  Printf.printf "str id: %s\n" (show_str (Ax_extract.Params.string "id" ctx));
  Printf.printf
    "str_opt missing: %s\n"
    (show_opt_str (Ax_extract.Params.string_opt "nope" ctx));
  Printf.printf "uuid ok: %s\n" (show_str (Ax_extract.Params.uuid "uid" ctx));
  let bad = get_ctx "/u/x" "" (rparams [ "uid", "not-a-uuid" ]) in
  Printf.printf "uuid bad: %s\n" (show_str (Ax_extract.Params.uuid "uid" bad));
  Printf.printf "int nonnumeric: %s\n" (show_int (Ax_extract.Params.int "uid" bad));
  [%expect
    {|
    int id: Ok(42)
    int missing: Error(Missing_field(params,nope))
    str id: Ok(42)
    str_opt missing: Ok(None)
    uuid ok: Ok(123e4567-e89b-12d3-a456-426614174000)
    uuid bad: Error(Invalid_format(params,uid,uuid,"not-a-uuid"))
    int nonnumeric: Error(Invalid_format(params,uid,int,"not-a-uuid"))
    |}]
;;

let%expect_test "optional typed extractors: int_opt, uuid_opt" =
  let ctx = get_ctx "/u/42" "page=7&bad=" (rparams [ "id", "42" ]) in
  Printf.printf
    "params int_opt id: %s\n"
    (show_opt string_of_int (Ax_extract.Params.int_opt "id" ctx));
  Printf.printf
    "params int_opt missing: %s\n"
    (show_opt string_of_int (Ax_extract.Params.int_opt "nope" ctx));
  Printf.printf
    "params uuid_opt missing: %s\n"
    (show_opt (fun s -> s) (Ax_extract.Params.uuid_opt "nope" ctx));
  Printf.printf
    "query int_opt page: %s\n"
    (show_opt string_of_int (Ax_extract.Query.int_opt "page" ctx));
  Printf.printf
    "query int_opt missing: %s\n"
    (show_opt string_of_int (Ax_extract.Query.int_opt "nope" ctx));
  Printf.printf
    "query int_opt bad: %s\n"
    (show_opt string_of_int (Ax_extract.Query.int_opt "bad" ctx));
  [%expect
    {|
    params int_opt id: Ok(Some 42)
    params int_opt missing: Ok(None)
    params uuid_opt missing: Ok(None)
    query int_opt page: Ok(Some 7)
    query int_opt missing: Ok(None)
    query int_opt bad: Error(Invalid_format(query,bad,int,""))
    |}]
;;

let%expect_test "query extraction with percent-decoding" =
  let ctx =
    get_ctx "/s" "page=2&name=alice%20smith&empty=&plus=a+b&flag" Ax_router.Params.empty
  in
  Printf.printf "int page: %s\n" (show_int (Ax_extract.Query.int "page" ctx));
  Printf.printf "str name: %s\n" (show_str (Ax_extract.Query.string "name" ctx));
  Printf.printf "str empty: %s\n" (show_str (Ax_extract.Query.string "empty" ctx));
  Printf.printf "str plus: %s\n" (show_str (Ax_extract.Query.string "plus" ctx));
  Printf.printf "str flag(no =): %s\n" (show_str (Ax_extract.Query.string "flag" ctx));
  Printf.printf "str missing: %s\n" (show_str (Ax_extract.Query.string "nope" ctx));
  Printf.printf "int bad: %s\n" (show_int (Ax_extract.Query.int "name" ctx));
  let badq = get_ctx "/s" "x=%ZZ&y=1" Ax_router.Params.empty in
  Printf.printf "malformed pct: %s\n" (show_str (Ax_extract.Query.string "x" badq));
  Printf.printf
    "malformed pct other key: %s\n"
    (show_str (Ax_extract.Query.string "y" badq));
  [%expect
    {|
    int page: Ok(2)
    str name: Ok(alice smith)
    str empty: Ok()
    str plus: Ok(a b)
    str flag(no =): Ok()
    str missing: Error(Missing_field(query,nope))
    int bad: Error(Invalid_format(query,name,int,"alice smith"))
    malformed pct: Error(Invalid_format(query,x,percent-encoded,"x=%ZZ"))
    malformed pct other key: Error(Invalid_format(query,x,percent-encoded,"x=%ZZ"))
    |}]
;;

let%expect_test "header extraction is case-insensitive" =
  let ctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "x-token", "abc123"; "X-Other", "def" ])
      Body.empty
      Ax_router.Params.empty
  in
  Printf.printf "get x-token: %s\n" (show_str (Ax_extract.Headers.string "x-token" ctx));
  Printf.printf "get X-TOKEN: %s\n" (show_str (Ax_extract.Headers.string "X-TOKEN" ctx));
  Printf.printf "get missing: %s\n" (show_str (Ax_extract.Headers.string "nope" ctx));
  Printf.printf
    "get_opt missing: %s\n"
    (show_opt_str (Ax_extract.Headers.string_opt "nope" ctx));
  [%expect
    {|
    get x-token: Ok(abc123)
    get X-TOKEN: Ok(abc123)
    get missing: Error(Missing_field(headers,nope))
    get_opt missing: Ok(None)
    |}]
;;

let%expect_test "cookie extraction parses Cookie header" =
  let ctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", "session=abc123; theme=dark; flag=" ])
      Body.empty
      Ax_router.Params.empty
  in
  Printf.printf "session: %s\n" (show_str (Ax_extract.Cookies.string "session" ctx));
  Printf.printf "theme: %s\n" (show_str (Ax_extract.Cookies.string "theme" ctx));
  Printf.printf "flag: %s\n" (show_str (Ax_extract.Cookies.string "flag" ctx));
  Printf.printf "missing: %s\n" (show_str (Ax_extract.Cookies.string "nope" ctx));
  let nohdr = get_ctx "/" "" Ax_router.Params.empty in
  Printf.printf
    "no cookie header: %s\n"
    (show_str (Ax_extract.Cookies.string "session" nohdr));
  let pct =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", "a=%41%42; b=%ZZ" ])
      Body.empty
      Ax_router.Params.empty
  in
  Printf.printf "pct decoded: %s\n" (show_str (Ax_extract.Cookies.string "a" pct));
  Printf.printf "pct malformed: %s\n" (show_str (Ax_extract.Cookies.string "b" pct));
  [%expect
    {|
    session: Ok(abc123)
    theme: Ok(dark)
    flag: Ok()
    missing: Error(Missing_field(cookies,nope))
    no cookie header: Error(Missing_field(cookies,session))
    pct decoded: Error(Invalid_format(cookies,b,percent-encoded," b=%ZZ"))
    pct malformed: Error(Invalid_format(cookies,b,percent-encoded," b=%ZZ"))
    |}]
;;

let%expect_test "cookie int and int_opt extraction" =
  let ctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", "pos=42; neg=-7; zero=0; empty=; bad=xyz" ])
      Body.empty
      Ax_router.Params.empty
  in
  Printf.printf "int pos: %s\n" (show_int (Ax_extract.Cookies.int "pos" ctx));
  Printf.printf "int neg: %s\n" (show_int (Ax_extract.Cookies.int "neg" ctx));
  Printf.printf "int zero: %s\n" (show_int (Ax_extract.Cookies.int "zero" ctx));
  Printf.printf "int missing: %s\n" (show_int (Ax_extract.Cookies.int "nope" ctx));
  Printf.printf "int empty: %s\n" (show_int (Ax_extract.Cookies.int "empty" ctx));
  Printf.printf "int bad: %s\n" (show_int (Ax_extract.Cookies.int "bad" ctx));
  Printf.printf "int_opt pos: %s\n" (show_opt_int (Ax_extract.Cookies.int_opt "pos" ctx));
  Printf.printf
    "int_opt missing: %s\n"
    (show_opt_int (Ax_extract.Cookies.int_opt "nope" ctx));
  Printf.printf
    "int_opt empty: %s\n"
    (show_opt_int (Ax_extract.Cookies.int_opt "empty" ctx));
  Printf.printf "int_opt bad: %s\n" (show_opt_int (Ax_extract.Cookies.int_opt "bad" ctx));
  [%expect
    {|
    int pos: Ok(42)
    int neg: Ok(-7)
    int zero: Ok(0)
    int missing: Error(Missing_field(cookies,nope))
    int empty: Error(Invalid_format(cookies,empty,int,""))
    int bad: Error(Invalid_format(cookies,bad,int,"xyz"))
    int_opt pos: Ok(Some 42)
    int_opt missing: Ok(None)
    int_opt empty: Error(Invalid_format(cookies,empty,int,""))
    int_opt bad: Error(Invalid_format(cookies,bad,int,"xyz"))
    |}]
;;

let%expect_test "body raw, max_bytes, consumed, json" =
  let body = Body.of_string "hello world" in
  let ctx = mk_ctx Method.Post "/" "" Headers.empty body Ax_router.Params.empty in
  Printf.printf "raw: %s\n" (show_str (Ax_extract.Body.raw ctx));
  Printf.printf "raw again (consumed): %s\n" (show_str (Ax_extract.Body.raw ctx));
  let ctx2 =
    mk_ctx
      Method.Post
      "/"
      ""
      Headers.empty
      (Body.of_string "12345")
      Ax_router.Params.empty
  in
  Printf.printf
    "too large: %s\n"
    (show_str (Ax_extract.Body.raw_bounded ~max_bytes:3 ctx2));
  let ctx3 =
    mk_ctx
      Method.Post
      "/"
      ""
      Headers.empty
      (Body.of_string "12345")
      Ax_router.Params.empty
  in
  Printf.printf "fits: %s\n" (show_str (Ax_extract.Body.raw_bounded ~max_bytes:5 ctx3));
  let json_ok =
    Ax_extract.Json.json (fun s -> if s = "hello world" then Ok 42 else Error "mismatch")
  in
  let jctx =
    mk_ctx
      Method.Post
      "/"
      ""
      Headers.empty
      (Body.of_string "hello world")
      Ax_router.Params.empty
  in
  Printf.printf "json ok: %s\n" (show_int (json_ok jctx));
  let json_err = Ax_extract.Json.json (fun _ -> Error "decoder says no") in
  let jctx2 =
    mk_ctx Method.Post "/" "" Headers.empty (Body.of_string "{}") Ax_router.Params.empty
  in
  Printf.printf "json decoder error: %s\n" (show_int (json_err jctx2));
  let jctx3 = mk_ctx Method.Post "/" "" Headers.empty Body.empty Ax_router.Params.empty in
  Printf.printf "json empty body: %s\n" (show_int (json_ok jctx3));
  [%expect
    {|
    raw: Ok(hello world)
    raw again (consumed): Error(Body_consumed(body))
    too large: Error(Body_too_large(5>3))
    fits: Ok(12345)
    json ok: Ok(42)
    json decoder error: Error(Invalid_format(json,body,valid JSON value (decoder says no),"{}"))
    json empty body: Error(Malformed_json(""))
    |}]
;;

let%expect_test "combinators let* let+ and+" =
  let ctx = get_ctx "/u/7" "page=3" (rparams [ "id", "7" ]) in
  let both =
    Ax_extract.( and+ ) (Ax_extract.Params.int "id") (Ax_extract.Query.int "page")
  in
  Printf.printf "and+: %s\n" (show (fun (a, b) -> Printf.sprintf "%d,%d" a b) (both ctx));
  let chained =
    Ax_extract.( let* ) (Ax_extract.Params.int "id") (fun id ->
      Ax_extract.( let+ ) (Ax_extract.Query.int "page") (fun page -> id + page))
  in
  Printf.printf "let*+let+: %s\n" (show_int (chained ctx));
  let failing =
    Ax_extract.( let* ) (Ax_extract.Params.int "missing") (fun _ ->
      Ax_extract.Query.int "page")
  in
  Printf.printf "let* short-circuit: %s\n" (show_int (failing ctx));
  [%expect
    {|
    and+: Ok(7,3)
    let*+let+: Ok(10)
    let* short-circuit: Error(Missing_field(params,missing))
    |}]
;;

(* ---------- QCheck properties ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int
let gen_char = QCheck.map (fun i -> Char.chr (i land 0xFF)) gen_natural
let cap n s = if String.length s > n then String.sub s 0 n else s

let take n l =
  let rec go n acc l =
    if n <= 0
    then List.rev acc
    else (
      match l with
      | [] -> List.rev acc
      | x :: t -> go (n - 1) (x :: acc) t)
  in
  go n [] l
;;

let gen_string =
  QCheck.map
    (fun cs -> cap 32 (String.concat "" (List.map (fun c -> String.make 1 c) cs)))
    (QCheck.list gen_char)
;;

let gen_pairs =
  QCheck.map (fun ps -> take 8 ps) (QCheck.list (QCheck.pair gen_string gen_string))
;;

let is_unreserved c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '-'
  || c = '.'
  || c = '_'
  || c = '~'
;;

let enc s =
  String.concat
    ""
    (List.init (String.length s) (fun i ->
       let c = s.[i] in
       if is_unreserved c then String.make 1 c else Printf.sprintf "%%%02X" (Char.code c)))
;;

let check_query_roundtrip pairs =
  let query = String.concat "&" (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs) in
  let ctx = get_ctx "/" query Ax_router.Params.empty in
  List.iter
    (fun (k, _) ->
       let expected = List.assoc k pairs in
       match Ax_extract.Query.string k ctx with
       | Ok v -> assert (v = expected)
       | Error _ -> assert false)
    pairs;
  true
;;

let check_cookie_roundtrip pairs =
  let cookie = String.concat "; " (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs) in
  let ctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", cookie ])
      Body.empty
      Ax_router.Params.empty
  in
  List.iter
    (fun (k, _) ->
       let expected = List.assoc k pairs in
       match Ax_extract.Cookies.string k ctx with
       | Ok v -> assert (v = expected)
       | Error _ -> assert false)
    pairs;
  true
;;

let check_cookie_int n =
  let c = Cookie.session "n" (string_of_int n) in
  let ctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", Cookie.name c ^ "=" ^ Cookie.value c ])
      Body.empty
      Ax_router.Params.empty
  in
  (match Ax_extract.Cookies.int "n" ctx with
   | Ok v -> assert (v = n)
   | Error _ -> assert false);
  true
;;

let%expect_test "query and cookie round-trip properties" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"query round-trip" gen_pairs check_query_roundtrip);
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"cookie round-trip" gen_pairs check_cookie_roundtrip);
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"cookie int round-trip" QCheck.int check_cookie_int);
  [%expect {| |}]
;;

let gen_bad_pct =
  let non_hex =
    "ghijklmnopqrstuvwxyzGHIJKLMNOPQRSTUVWXYZ!@#$%^&*()_+-=[]{}|;:,.<>?/\\\"'`~ "
  in
  QCheck.map
    (fun cs -> cap 14 ("%" ^ String.concat "" (List.map (fun c -> String.make 1 c) cs)))
    (QCheck.list
       (QCheck.map (fun i -> non_hex.[i mod String.length non_hex]) gen_natural))
;;

let check_malformed_safe bad =
  let qctx = get_ctx "/" ("x=" ^ bad) Ax_router.Params.empty in
  (match Ax_extract.Query.string "x" qctx with
   | Error (Ax_extract.Extractor.Invalid_format { source = "query" }) -> ()
   | _ -> assert false);
  let cctx =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "cookie", "c=" ^ bad ])
      Body.empty
      Ax_router.Params.empty
  in
  (match Ax_extract.Cookies.string "c" cctx with
   | Error (Ax_extract.Extractor.Invalid_format { source = "cookies" }) -> ()
   | _ -> assert false);
  true
;;

let%expect_test "malformed percent-encoding never succeeds" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"malformed pct safety" gen_bad_pct check_malformed_safe);
  [%expect {| |}]
;;

let check_body_limit (m, n) =
  let body_str = String.make m 'x' in
  let ctx =
    mk_ctx
      Method.Post
      "/"
      ""
      Headers.empty
      (Body.of_string body_str)
      Ax_router.Params.empty
  in
  (match Ax_extract.Body.raw_bounded ~max_bytes:n ctx with
   | Ok s ->
     assert (m <= n);
     assert (s = body_str)
   | Error (Ax_extract.Extractor.Body_too_large { max_bytes; actual_bytes }) ->
     assert (max_bytes = n);
     assert (actual_bytes = m);
     assert (m > n)
   | _ -> assert false);
  true
;;

let%expect_test "body max_bytes limit property" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"body limit"
       (QCheck.pair (QCheck.int_range 0 64) (QCheck.int_range 0 128))
       check_body_limit);
  [%expect {| |}]
;;

let check_int_oracle s =
  let ctx = get_ctx "/" ("n=" ^ enc s) Ax_router.Params.empty in
  let expected =
    try Ok (int_of_string s) with
    | _ -> Error ()
  in
  (match Ax_extract.Query.int "n" ctx, expected with
   | Ok i, Ok j -> assert (i = j)
   | Error (Ax_extract.Extractor.Invalid_format _), Error () -> ()
   | _ -> assert false);
  true
;;

let%expect_test "int extraction matches int_of_string oracle" =
  QCheck.Test.check_exn (QCheck.Test.make ~name:"int oracle" gen_string check_int_oracle);
  [%expect {| |}]
;;

(* ---------- Form extraction ---------- *)

let form_ctx ?ct body =
  let req_headers =
    match ct with
    | Some c -> headers [ "content-type", c ]
    | None -> Headers.empty
  in
  mk_ctx Method.Post "/login" "" req_headers (Body.of_string body) Ax_router.Params.empty
;;

let%expect_test "form extraction: fields, decoding, combinators" =
  let ctx =
    form_ctx
      ~ct:"application/x-www-form-urlencoded"
      "email=a%40b.com&remember=on&n=42&flag&q=a+b&x=a%20b"
  in
  Printf.printf "email: %s\n" (show_str (Ax_extract.Form.string "email" ctx));
  Printf.printf
    "remember opt: %s\n"
    (show_opt_str (Ax_extract.Form.string_opt "remember" ctx));
  Printf.printf "n int: %s\n" (show_int (Ax_extract.Form.int "n" ctx));
  Printf.printf "flag bare: %s\n" (show_str (Ax_extract.Form.string "flag" ctx));
  Printf.printf "q plus: %s\n" (show_str (Ax_extract.Form.string "q" ctx));
  Printf.printf "x pct20: %s\n" (show_str (Ax_extract.Form.string "x" ctx));
  Printf.printf "missing opt: %s\n" (show_opt_str (Ax_extract.Form.string_opt "nope" ctx));
  Printf.printf "missing req: %s\n" (show_str (Ax_extract.Form.string "nope" ctx));
  let both =
    Ax_extract.( and+ )
      (Ax_extract.Form.string "email")
      (Ax_extract.Form.string_opt "remember")
  in
  Printf.printf
    "and+ reuse same ctx: %s\n"
    (show
       (fun (a, b) ->
          a
          ^ "|"
          ^
          match b with
          | Some s -> s
          | None -> "-")
       (both ctx));
  [%expect
    {|
    email: Ok(a@b.com)
    remember opt: Ok(Some on)
    n int: Ok(42)
    flag bare: Ok()
    q plus: Ok(a b)
    x pct20: Ok(a b)
    missing opt: Ok(None)
    missing req: Error(Missing_field(form,nope))
    and+ reuse same ctx: Ok(a@b.com|on)
    |}]
;;

let%expect_test "form content-type gate and errors" =
  let charset = form_ctx ~ct:"application/x-www-form-urlencoded; charset=UTF-8" "a=1" in
  Printf.printf "charset ok: %s\n" (show_str (Ax_extract.Form.string "a" charset));
  let upper = form_ctx ~ct:"Application/X-WWW-Form-Urlencoded" "a=2" in
  Printf.printf "case ok: %s\n" (show_str (Ax_extract.Form.string "a" upper));
  let json = form_ctx ~ct:"application/json" "a=1" in
  Printf.printf "json ct: %s\n" (show_str (Ax_extract.Form.string "a" json));
  let missing = form_ctx "a=1" in
  Printf.printf "no ct: %s\n" (show_str (Ax_extract.Form.string "a" missing));
  let bad_int = form_ctx ~ct:"application/x-www-form-urlencoded" "n=abc" in
  Printf.printf "bad int: %s\n" (show_int (Ax_extract.Form.int "n" bad_int));
  let opt_bad_int = form_ctx ~ct:"application/x-www-form-urlencoded" "n=abc" in
  Printf.printf
    "opt bad int: %s\n"
    (show_opt string_of_int (Ax_extract.Form.int_opt "n" opt_bad_int));
  let small = form_ctx ~ct:"application/x-www-form-urlencoded" "abcdef=1" in
  Printf.printf
    "too small: %s\n"
    (show_str (Ax_extract.Form.string ~max_bytes:4 "abcdef" small));
  [%expect
    {|
    charset ok: Ok(1)
    case ok: Ok(2)
    json ct: Error(Invalid_format(form,content-type,application/x-www-form-urlencoded,"application/json"))
    no ct: Error(Missing_field(form,content-type))
    bad int: Error(Invalid_format(form,n,int,"abc"))
    opt bad int: Error(Invalid_format(form,n,int,"abc"))
    too small: Error(Body_too_large(8>4))
    |}]
;;

(* ---------- Form + Cookie QCheck properties ---------- *)

let check_form_roundtrip pairs =
  let form = String.concat "&" (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs) in
  let ctx =
    mk_ctx
      Method.Post
      "/f"
      ""
      (headers [ "content-type", "application/x-www-form-urlencoded" ])
      (Body.of_string form)
      Ax_router.Params.empty
  in
  List.iter
    (fun (k, _) ->
       let expected = List.assoc k pairs in
       match Ax_extract.Form.string k ctx with
       | Ok v -> assert (v = expected)
       | Error _ -> assert false)
    pairs;
  true
;;

let%expect_test "form urlencoded round-trip property" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"form round-trip" gen_pairs check_form_roundtrip);
  [%expect {| |}]
;;

(* Cookie names drop '%' so the Set-Cookie name=value prefix survives
   Ax_extract.Cookies' percent-decoding of keys; values exclude '%', ';', and
   whitespace for the same reason. *)
let cookie_name_chars =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789!#$&'*+-.^_`|~"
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

let check_set_cookie_roundtrip (name, value) =
  match Cookie.make name value with
  | Error _ -> false
  | Ok c ->
    let line = Cookie.to_set_cookie_header c in
    let prefix =
      match String.index_opt line ';' with
      | Some i -> String.sub line 0 i
      | None -> line
    in
    let ctx =
      mk_ctx
        Method.Get
        "/"
        ""
        (headers [ "cookie", prefix ])
        Body.empty
        Ax_router.Params.empty
    in
    (match Ax_extract.Cookies.string name ctx with
     | Ok v -> assert (v = value)
     | Error _ -> assert false);
    true
;;

let%expect_test "set-cookie to Ax_extract.Cookies round-trip" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"set-cookie round-trip"
       (QCheck.pair gen_cookie_name gen_cookie_value)
       check_set_cookie_roundtrip);
  [%expect {| |}]
;;

(* ---------- Multipart ---------- *)

let mp_body ~boundary parts =
  String.concat
    ""
    (List.map
       (fun (hs, data) -> "--" ^ boundary ^ "\r\n" ^ hs ^ "\r\n\r\n" ^ data ^ "\r\n")
       parts)
  ^ "--"
  ^ boundary
  ^ "--\r\n"
;;

let mp_part name value = "Content-Disposition: form-data; name=\"" ^ name ^ "\"", value

let mp_file name filename ctype data =
  ( ("Content-Disposition: form-data; name=\""
     ^ name
     ^ "\"; filename=\""
     ^ filename
     ^ "\""
     ^
     match ctype with
     | Some ct -> "\r\nContent-Type: " ^ ct
     | None -> "")
  , data )
;;

let%expect_test "multipart parse: fields, files, content-type default" =
  let b = "axbnd" in
  let body =
    mp_body
      ~boundary:b
      [ mp_part "title" "hello world"
      ; mp_file "doc" "a.txt" (Some "text/plain") "file-bytes"
      ; mp_file "bin" "b.bin" None "rawdata"
        (* filename before name: [name=] must not match inside [filename=] *)
      ; "Content-Disposition: form-data; filename=\"rev.txt\"; name=\"rev\"", "reversed"
      ]
  in
  match
    Ax_extract.Multipart.parse Ax_extract.Multipart.default_limits ~boundary:b ~body
  with
  | Error e -> print_endline ("Error " ^ err_str e)
  | Ok t ->
    Printf.printf
      "title=%S\n"
      (Option.value (Ax_extract.Multipart.field "title" t) ~default:"?");
    List.iter
      (fun (f : Ax_extract.Multipart.file) ->
         Printf.printf
           "file %s %s %s %dB\n"
           f.field_name
           f.filename
           f.content_type
           (String.length f.data))
      t.files;
    [%expect
      {|
      title="hello world"
      file doc a.txt text/plain 10B
      file bin b.bin application/octet-stream 7B
      file rev rev.txt application/octet-stream 8B
      |}]
;;

let%expect_test "multipart extractor: content-type and boundary airlocks" =
  let mk ct body =
    mk_ctx
      Method.Post
      "/upload"
      ""
      (headers [ "content-type", ct ])
      (Body.of_string body)
      Ax_router.Params.empty
  in
  let b = "b1" in
  let good = mp_body ~boundary:b [ mp_part "x" "1" ] in
  Printf.printf
    "good=%s\n"
    (match
       Ax_extract.Multipart.multipart (mk "multipart/form-data; boundary=b1" good)
     with
     | Ok t -> "Ok fields=" ^ string_of_int (List.length t.fields)
     | Error e -> "Error " ^ err_str e);
  Printf.printf
    "plain=%s\n"
    (match Ax_extract.Multipart.multipart (mk "text/plain" good) with
     | Ok _ -> "Ok?!"
     | Error e -> err_str e);
  Printf.printf
    "nobnd=%s\n"
    (match Ax_extract.Multipart.multipart (mk "multipart/form-data" good) with
     | Ok _ -> "Ok?!"
     | Error e -> err_str e);
  Printf.printf
    "malformed=%s\n"
    (match
       Ax_extract.Multipart.multipart (mk "multipart/form-data; boundary=b1" "garbage")
     with
     | Ok _ -> "Ok?!"
     | Error e -> err_str e);
  [%expect
    {|
    good=Ok fields=1
    plain=Invalid_format(multipart,content-type,multipart/form-data,"text/plain")
    nobnd=Invalid_format(multipart,boundary,boundary parameter,"multipart/form-data")
    malformed=Invalid_format(multipart,boundary,--b1,"garbage")
    |}]
;;

let%expect_test "multipart_limited: field/file/total bounds" =
  let lim : Ax_extract.Multipart.limits =
    { max_parts = 2; max_field_bytes = 4; max_file_bytes = 8; max_total_bytes = 256 }
  in
  let run body =
    let ctx =
      mk_ctx
        Method.Post
        "/up"
        ""
        (headers [ "content-type", "multipart/form-data; boundary=bb" ])
        (Body.of_string body)
        Ax_router.Params.empty
    in
    match Ax_extract.Multipart.multipart_limited lim ctx with
    | Ok t ->
      Printf.sprintf "Ok f=%d files=%d" (List.length t.fields) (List.length t.files)
    | Error e -> "Error " ^ err_str e
  in
  let b = "bb" in
  Printf.printf "ok=%s\n" (run (mp_body ~boundary:b [ mp_part "a" "1234" ]));
  Printf.printf "bigfield=%s\n" (run (mp_body ~boundary:b [ mp_part "a" "12345" ]));
  Printf.printf
    "bigfile=%s\n"
    (run (mp_body ~boundary:b [ mp_file "f" "x.bin" None "012345678" ]));
  Printf.printf
    "toomany=%s\n"
    (run (mp_body ~boundary:b [ mp_part "a" "1"; mp_part "b" "2"; mp_part "c" "3" ]));
  [%expect
    {|
    ok=Ok f=1 files=0
    bigfield=Error Body_too_large(5>4)
    bigfile=Error Body_too_large(9>8)
    toomany=Error Invalid_format(multipart,parts,<= 2,"")
    |}]
;;

(* QCheck: generated alnum fields round-trip through build -> parse *)

let gen_mp_token =
  QCheck.map
    (fun n ->
       let s = Printf.sprintf "%x" n in
       String.sub s 0 (min 10 (String.length s)))
    QCheck.nat
;;

let gen_mp_field = QCheck.pair gen_mp_token (QCheck.map string_of_int QCheck.nat)
let gen_mp_fields = QCheck.list_size (QCheck.Gen.int_range 1 6) gen_mp_field

let check_mp_roundtrip fields =
  let b = "qcbnd" in
  let body = mp_body ~boundary:b (List.map (fun (k, v) -> mp_part k v) fields) in
  match
    Ax_extract.Multipart.parse Ax_extract.Multipart.default_limits ~boundary:b ~body
  with
  | Error e ->
    Printf.printf "unexpected parse error: %s\n" (err_str e);
    false
  | Ok t -> t.fields = fields
;;

let%expect_test "multipart field round-trip property" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"multipart fields round-trip"
       gen_mp_fields
       check_mp_roundtrip);
  [%expect {| |}]
;;
