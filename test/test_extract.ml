open Core
open Ax_types

(* ---------- helpers ---------- *)

let headers l = match Headers.of_list l with Ok h -> h | Error e -> failwith e

let rparams l =
  match Router.Params.of_list l with Ok p -> p | Error e -> failwith e

let mk_ctx m path query req_headers body rp =
  let req =
    Request.make m (Request.Target.make path ~query) Version.Http11 req_headers body
  in
  Context.create req rp

let get_ctx path query rp =
  mk_ctx Method.Get path query Headers.empty Body.empty rp

let err_str = function
  | Extract.Extractor.Missing_field { source; name } ->
    Printf.sprintf "Missing_field(%s,%s)" source name
  | Extract.Extractor.Invalid_format { source; name; expected; raw } ->
    Printf.sprintf "Invalid_format(%s,%s,%s,%S)" source name expected raw
  | Extract.Extractor.Body_too_large { max_bytes; actual_bytes } ->
    Printf.sprintf "Body_too_large(%d>%d)" actual_bytes max_bytes
  | Extract.Extractor.Malformed_json m -> Printf.sprintf "Malformed_json(%S)" m
  | Extract.Extractor.Body_consumed { source } ->
    Printf.sprintf "Body_consumed(%s)" source

let show f r =
  match r with
  | Ok v -> Printf.sprintf "Ok(%s)" (f v)
  | Error e -> Printf.sprintf "Error(%s)" (err_str e)

let show_int = show string_of_int
let show_str = show (fun s -> s)
let show_opt f = show (function Some v -> "Some " ^ f v | None -> "None")
let show_opt_str = show_opt (fun s -> s)

(* ---------- snapshot tests ---------- *)

let%expect_test "params extraction: int, string, opt, uuid" =
  let ctx =
    get_ctx "/users/42" "" (rparams [ ("id", "42"); ("uid", "123e4567-e89b-12d3-a456-426614174000") ])
  in
  Printf.printf "int id: %s\n" (show_int (Extract.Params.int "id" ctx));
  Printf.printf "int missing: %s\n" (show_int (Extract.Params.int "nope" ctx));
  Printf.printf "str id: %s\n" (show_str (Extract.Params.string "id" ctx));
  Printf.printf "str_opt missing: %s\n"
    (show_opt_str (Extract.Params.string_opt "nope" ctx));
  Printf.printf "uuid ok: %s\n" (show_str (Extract.Params.uuid "uid" ctx));
  let bad = get_ctx "/u/x" "" (rparams [ ("uid", "not-a-uuid") ]) in
  Printf.printf "uuid bad: %s\n" (show_str (Extract.Params.uuid "uid" bad));
  Printf.printf "int nonnumeric: %s\n"
    (show_int (Extract.Params.int "uid" bad));
  [%expect {|
    int id: Ok(42)
    int missing: Error(Missing_field(params,nope))
    str id: Ok(42)
    str_opt missing: Ok(None)
    uuid ok: Ok(123e4567-e89b-12d3-a456-426614174000)
    uuid bad: Error(Invalid_format(params,uid,uuid,"not-a-uuid"))
    int nonnumeric: Error(Invalid_format(params,uid,int,"not-a-uuid"))
    |}]

let%expect_test "optional typed extractors: int_opt, uuid_opt" =
  let ctx =
    get_ctx "/u/42" "page=7&bad=" (rparams [ ("id", "42") ])
  in
  Printf.printf "params int_opt id: %s\n"
    (show_opt string_of_int (Extract.Params.int_opt "id" ctx));
  Printf.printf "params int_opt missing: %s\n"
    (show_opt string_of_int (Extract.Params.int_opt "nope" ctx));
  Printf.printf "params uuid_opt missing: %s\n"
    (show_opt (fun s -> s) (Extract.Params.uuid_opt "nope" ctx));
  Printf.printf "query int_opt page: %s\n"
    (show_opt string_of_int (Extract.Query.int_opt "page" ctx));
  Printf.printf "query int_opt missing: %s\n"
    (show_opt string_of_int (Extract.Query.int_opt "nope" ctx));
  Printf.printf "query int_opt bad: %s\n"
    (show_opt string_of_int (Extract.Query.int_opt "bad" ctx));
  [%expect {|
    params int_opt id: Ok(Some 42)
    params int_opt missing: Ok(None)
    params uuid_opt missing: Ok(None)
    query int_opt page: Ok(Some 7)
    query int_opt missing: Ok(None)
    query int_opt bad: Error(Invalid_format(query,bad,int,""))
    |}]

let%expect_test "Extract.handle collapses run/match boilerplate" =
  let ctx = get_ctx "/u/1" "page=2" Router.Params.empty in
  let body_of r =
    match Body.take (Response.body r) with Some s -> s | None -> "<taken>"
  in
  let ok =
    Extract.handle (Extract.Query.int "page")
      (fun page _ -> Response.text (Printf.sprintf "page=%d" page))
      ctx
  in
  Printf.printf "ok: %d %s\n" (Response.status_code ok) (body_of ok);
  let missing =
    Extract.handle (Extract.Query.int "missing")
      (fun _ _ -> Response.text "unreachable")
      ctx
  in
  Printf.printf "missing: %d %s\n"
    (Response.status_code missing) (body_of missing);
  let custom =
    Extract.handle
      ~on_error:(fun _ -> Response.text ~status:Status.payload_too_large "teapot")
      (Extract.Query.int "missing")
      (fun _ _ -> Response.text "unreachable")
      ctx
  in
  Printf.printf "custom: %d %s\n"
    (Response.status_code custom) (body_of custom);
  [%expect {|
    ok: 200 page=2
    missing: 400 query: missing field "missing"
    custom: 413 teapot
    |}]

let%expect_test "query extraction with percent-decoding" =
  let ctx =
    get_ctx "/s" "page=2&name=alice%20smith&empty=&plus=a+b&flag"
      Router.Params.empty
  in
  Printf.printf "int page: %s\n" (show_int (Extract.Query.int "page" ctx));
  Printf.printf "str name: %s\n" (show_str (Extract.Query.string "name" ctx));
  Printf.printf "str empty: %s\n" (show_str (Extract.Query.string "empty" ctx));
  Printf.printf "str plus: %s\n" (show_str (Extract.Query.string "plus" ctx));
  Printf.printf "str flag(no =): %s\n" (show_str (Extract.Query.string "flag" ctx));
  Printf.printf "str missing: %s\n" (show_str (Extract.Query.string "nope" ctx));
  Printf.printf "int bad: %s\n"
    (show_int
       (Extract.Query.int "name" ctx));
  let badq = get_ctx "/s" "x=%ZZ&y=1" Router.Params.empty in
  Printf.printf "malformed pct: %s\n" (show_str (Extract.Query.string "x" badq));
  Printf.printf "malformed pct other key: %s\n"
    (show_str (Extract.Query.string "y" badq));
  [%expect {|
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

let%expect_test "header extraction is case-insensitive" =
  let ctx =
    mk_ctx Method.Get "/" ""
      (headers [ ("x-token", "abc123"); ("X-Other", "def") ])
      Body.empty Router.Params.empty
  in
  Printf.printf "get x-token: %s\n" (show_str (Extract.Headers.string "x-token" ctx));
  Printf.printf "get X-TOKEN: %s\n" (show_str (Extract.Headers.string "X-TOKEN" ctx));
  Printf.printf "get missing: %s\n" (show_str (Extract.Headers.string "nope" ctx));
  Printf.printf "get_opt missing: %s\n"
    (show_opt_str (Extract.Headers.string_opt "nope" ctx));
  [%expect {|
    get x-token: Ok(abc123)
    get X-TOKEN: Ok(abc123)
    get missing: Error(Missing_field(headers,nope))
    get_opt missing: Ok(None)
    |}]

let%expect_test "cookie extraction parses Cookie header" =
  let ctx =
    mk_ctx Method.Get "/" ""
      (headers [ ("cookie", "session=abc123; theme=dark; flag=") ])
      Body.empty Router.Params.empty
  in
  Printf.printf "session: %s\n" (show_str (Extract.Cookies.string "session" ctx));
  Printf.printf "theme: %s\n" (show_str (Extract.Cookies.string "theme" ctx));
  Printf.printf "flag: %s\n" (show_str (Extract.Cookies.string "flag" ctx));
  Printf.printf "missing: %s\n" (show_str (Extract.Cookies.string "nope" ctx));
  let nohdr = get_ctx "/" "" Router.Params.empty in
  Printf.printf "no cookie header: %s\n" (show_str (Extract.Cookies.string "session" nohdr));
  let pct =
    mk_ctx Method.Get "/" ""
      (headers [ ("cookie", "a=%41%42; b=%ZZ") ])
      Body.empty Router.Params.empty
  in
  Printf.printf "pct decoded: %s\n" (show_str (Extract.Cookies.string "a" pct));
  Printf.printf "pct malformed: %s\n" (show_str (Extract.Cookies.string "b" pct));
  [%expect {|
    session: Ok(abc123)
    theme: Ok(dark)
    flag: Ok()
    missing: Error(Missing_field(cookies,nope))
    no cookie header: Error(Missing_field(cookies,session))
    pct decoded: Error(Invalid_format(cookies,b,percent-encoded," b=%ZZ"))
    pct malformed: Error(Invalid_format(cookies,b,percent-encoded," b=%ZZ"))
    |}]

let%expect_test "body raw, max_bytes, consumed, json" =
  let body = Body.of_bytes "hello world" in
  let ctx = mk_ctx Method.Post "/" "" Headers.empty body Router.Params.empty in
  Printf.printf "raw: %s\n" (show_str (Extract.Body.raw ctx));
  Printf.printf "raw again (consumed): %s\n"
    (show_str (Extract.Body.raw ctx));
  let ctx2 = mk_ctx Method.Post "/" "" Headers.empty (Body.of_bytes "12345") Router.Params.empty in
  Printf.printf "too large: %s\n" (show_str (Extract.Body.raw_bounded ~max_bytes:3 ctx2));
  let ctx3 = mk_ctx Method.Post "/" "" Headers.empty (Body.of_bytes "12345") Router.Params.empty in
  Printf.printf "fits: %s\n" (show_str (Extract.Body.raw_bounded ~max_bytes:5 ctx3));
  let json_ok = Extract.Json.json (fun s -> if s = "hello world" then Ok 42 else Error "mismatch") in
  let jctx = mk_ctx Method.Post "/" "" Headers.empty (Body.of_bytes "hello world") Router.Params.empty in
  Printf.printf "json ok: %s\n" (show_int (json_ok jctx));
  let json_err = Extract.Json.json (fun _ -> Error "decoder says no") in
  let jctx2 = mk_ctx Method.Post "/" "" Headers.empty (Body.of_bytes "{}") Router.Params.empty in
  Printf.printf "json decoder error: %s\n" (show_int (json_err jctx2));
  let jctx3 = mk_ctx Method.Post "/" "" Headers.empty Body.empty Router.Params.empty in
  Printf.printf "json empty body: %s\n" (show_int (json_ok jctx3));
  [%expect {|
    raw: Ok(hello world)
    raw again (consumed): Error(Body_consumed(body))
    too large: Error(Body_too_large(5>3))
    fits: Ok(12345)
    json ok: Ok(42)
    json decoder error: Error(Invalid_format(json,body,valid JSON value (decoder says no),"{}"))
    json empty body: Error(Malformed_json(""))
    |}]

let%expect_test "combinators let* let+ and+" =
  let ctx = get_ctx "/u/7" "page=3" (rparams [ ("id", "7") ]) in
  let both =
    Extract.( and+ ) (Extract.Params.int "id") (Extract.Query.int "page")
  in
  Printf.printf "and+: %s\n"
    (show (fun (a, b) -> Printf.sprintf "%d,%d" a b) (both ctx));
  let chained =
    Extract.( let* ) (Extract.Params.int "id") (fun id ->
        Extract.( let+ ) (Extract.Query.int "page") (fun page -> id + page))
  in
  Printf.printf "let*+let+: %s\n" (show_int (chained ctx));
  let failing =
    Extract.( let* ) (Extract.Params.int "missing") (fun _ ->
        Extract.Query.int "page")
  in
  Printf.printf "let* short-circuit: %s\n" (show_int (failing ctx));
  [%expect {|
    and+: Ok(7,3)
    let*+let+: Ok(10)
    let* short-circuit: Error(Missing_field(params,missing))
    |}]

(* ---------- QCheck properties ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int

let gen_char = QCheck.map (fun i -> Char.chr (i land 0xFF)) gen_natural

let cap n s = if String.length s > n then String.sub s 0 n else s

let take n l =
  let rec go n acc l =
    if n <= 0 then List.rev acc
    else
      match l with
      | [] -> List.rev acc
      | x :: t -> go (n - 1) (x :: acc) t
  in
  go n [] l

let gen_string =
  QCheck.map
    (fun cs ->
      cap 32
        (String.concat "" (List.map (fun c -> String.make 1 c) cs)))
    (QCheck.list gen_char)

let gen_pairs =
  QCheck.map
    (fun ps -> take 8 ps)
    (QCheck.list (QCheck.pair gen_string gen_string))

let is_unreserved c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '-'
  || c = '.'
  || c = '_'
  || c = '~'

let enc s =
  String.concat ""
    (List.init (String.length s) (fun i ->
       let c = s.[i] in
       if is_unreserved c then String.make 1 c
       else Printf.sprintf "%%%02X" (Char.code c)))

let check_query_roundtrip pairs =
  let query =
    String.concat "&"
      (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs)
  in
  let ctx = get_ctx "/" query Router.Params.empty in
  List.iter
    (fun (k, _) ->
      let expected = List.assoc k pairs in
      match Extract.Query.string k ctx with
      | Ok v -> assert (v = expected)
      | Error _ -> assert false)
    pairs;
  true

let check_cookie_roundtrip pairs =
  let cookie =
    String.concat "; "
      (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs)
  in
  let ctx =
    mk_ctx Method.Get "/" "" (headers [ ("cookie", cookie) ]) Body.empty
      Router.Params.empty
  in
  List.iter
    (fun (k, _) ->
      let expected = List.assoc k pairs in
      match Extract.Cookies.string k ctx with
      | Ok v -> assert (v = expected)
      | Error _ -> assert false)
    pairs;
  true

let%expect_test "query and cookie round-trip properties" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"query round-trip" gen_pairs check_query_roundtrip);
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"cookie round-trip" gen_pairs check_cookie_roundtrip);
  [%expect {| |}]

let gen_bad_pct =
  let non_hex =
    "ghijklmnopqrstuvwxyzGHIJKLMNOPQRSTUVWXYZ!@#$%^&*()_+-=[]{}|;:,.<>?/\\\"'`~ "
  in
  QCheck.map
    (fun cs ->
      cap 14
        ("%"
        ^ String.concat ""
            (List.map (fun c -> String.make 1 c) cs)))
    (QCheck.list
       (QCheck.map (fun i -> non_hex.[i mod String.length non_hex]) gen_natural))

let check_malformed_safe bad =
  let qctx = get_ctx "/" ("x=" ^ bad) Router.Params.empty in
  (match Extract.Query.string "x" qctx with
   | Error (Extract.Extractor.Invalid_format { source = "query" }) -> ()
   | _ -> assert false);
  let cctx =
    mk_ctx Method.Get "/" "" (headers [ ("cookie", "c=" ^ bad) ]) Body.empty
      Router.Params.empty
  in
  (match Extract.Cookies.string "c" cctx with
   | Error (Extract.Extractor.Invalid_format { source = "cookies" }) -> ()
   | _ -> assert false);
  true

let%expect_test "malformed percent-encoding never succeeds" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"malformed pct safety"
       gen_bad_pct check_malformed_safe);
  [%expect {| |}]

let check_body_limit (m, n) =
  let body_str = String.make m 'x' in
  let ctx =
    mk_ctx Method.Post "/" "" Headers.empty (Body.of_bytes body_str)
      Router.Params.empty
  in
  (match Extract.Body.raw_bounded ~max_bytes:n ctx with
   | Ok s ->
     assert (m <= n);
     assert (s = body_str)
   | Error (Extract.Extractor.Body_too_large { max_bytes; actual_bytes }) ->
     assert (max_bytes = n);
     assert (actual_bytes = m);
     assert (m > n)
   | _ -> assert false);
  true

let%expect_test "body max_bytes limit property" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"body limit"
       (QCheck.pair (QCheck.int_range 0 64) (QCheck.int_range 0 128))
       check_body_limit);
  [%expect {| |}]

let check_int_oracle s =
  let ctx = get_ctx "/" ("n=" ^ enc s) Router.Params.empty in
  let expected = try Ok (int_of_string s) with _ -> Error () in
  (match Extract.Query.int "n" ctx, expected with
   | Ok i, Ok j -> assert (i = j)
   | Error (Extract.Extractor.Invalid_format _), Error () -> ()
   | _ -> assert false);
  true

let%expect_test "int extraction matches int_of_string oracle" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"int oracle" gen_string check_int_oracle);
  [%expect {| |}]

(* ---------- Form extraction ---------- *)

let form_ctx ?ct body =
  let req_headers =
    match ct with
    | Some c -> headers [ ("content-type", c) ]
    | None -> Headers.empty
  in
  mk_ctx Method.Post "/login" "" req_headers (Body.of_string body)
    Router.Params.empty

let%expect_test "form extraction: fields, decoding, combinators" =
  let ctx =
    form_ctx ~ct:"application/x-www-form-urlencoded"
      "email=a%40b.com&remember=on&n=42&flag&q=a+b&x=a%20b"
  in
  Printf.printf "email: %s\n" (show_str (Extract.Form.string "email" ctx));
  Printf.printf "remember opt: %s\n"
    (show_opt_str (Extract.Form.string_opt "remember" ctx));
  Printf.printf "n int: %s\n" (show_int (Extract.Form.int "n" ctx));
  Printf.printf "flag bare: %s\n" (show_str (Extract.Form.string "flag" ctx));
  Printf.printf "q plus: %s\n" (show_str (Extract.Form.string "q" ctx));
  Printf.printf "x pct20: %s\n" (show_str (Extract.Form.string "x" ctx));
  Printf.printf "missing opt: %s\n"
    (show_opt_str (Extract.Form.string_opt "nope" ctx));
  Printf.printf "missing req: %s\n" (show_str (Extract.Form.string "nope" ctx));
  let both =
    Extract.( and+ ) (Extract.Form.string "email")
      (Extract.Form.string_opt "remember")
  in
  Printf.printf "and+ reuse same ctx: %s\n"
    (show (fun (a, b) -> a ^ "|" ^ (match b with Some s -> s | None -> "-"))
       (both ctx));
  [%expect {|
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

let%expect_test "form content-type gate and errors" =
  let charset =
    form_ctx ~ct:"application/x-www-form-urlencoded; charset=UTF-8" "a=1"
  in
  Printf.printf "charset ok: %s\n" (show_str (Extract.Form.string "a" charset));
  let upper =
    form_ctx ~ct:"Application/X-WWW-Form-Urlencoded" "a=2"
  in
  Printf.printf "case ok: %s\n" (show_str (Extract.Form.string "a" upper));
  let json = form_ctx ~ct:"application/json" "a=1" in
  Printf.printf "json ct: %s\n" (show_str (Extract.Form.string "a" json));
  let missing = form_ctx "a=1" in
  Printf.printf "no ct: %s\n" (show_str (Extract.Form.string "a" missing));
  let bad_int =
    form_ctx ~ct:"application/x-www-form-urlencoded" "n=abc" in
  Printf.printf "bad int: %s\n" (show_int (Extract.Form.int "n" bad_int));
  let opt_bad_int =
    form_ctx ~ct:"application/x-www-form-urlencoded" "n=abc" in
  Printf.printf "opt bad int: %s\n"
    (show_opt string_of_int (Extract.Form.int_opt "n" opt_bad_int));
  let small =
    form_ctx ~ct:"application/x-www-form-urlencoded" "abcdef=1" in
  Printf.printf "too small: %s\n"
    (show_str (Extract.Form.string ~max_bytes:4 "abcdef" small));
  [%expect {|
    charset ok: Ok(1)
    case ok: Ok(2)
    json ct: Error(Invalid_format(form,content-type,application/x-www-form-urlencoded,"application/json"))
    no ct: Error(Missing_field(form,content-type))
    bad int: Error(Invalid_format(form,n,int,"abc"))
    opt bad int: Error(Invalid_format(form,n,int,"abc"))
    too small: Error(Body_too_large(8>4))
    |}]

(* ---------- Form + Cookie QCheck properties ---------- *)

let check_form_roundtrip pairs =
  let form =
    String.concat "&"
      (List.map (fun (k, v) -> enc k ^ "=" ^ enc v) pairs)
  in
  let ctx =
    mk_ctx Method.Post "/f" ""
      (headers [ ("content-type", "application/x-www-form-urlencoded") ])
      (Body.of_string form) Router.Params.empty
  in
  List.iter
    (fun (k, _) ->
      let expected = List.assoc k pairs in
      match Extract.Form.string k ctx with
      | Ok v -> assert (v = expected)
      | Error _ -> assert false)
    pairs;
  true

let%expect_test "form urlencoded round-trip property" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"form round-trip" gen_pairs check_form_roundtrip);
  [%expect {| |}]

(* Cookie names drop '%' so the Set-Cookie name=value prefix survives
   Extract.Cookies' percent-decoding of keys; values exclude '%', ';', and
   whitespace for the same reason. *)
let cookie_name_chars =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789!#$&'*+-.^_`|~"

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

let cookie_value_chars =
  "!\"#$&'()*+,-./0123456789:<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~"

let gen_cookie_value =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list
       (QCheck.map
          (fun i -> cookie_value_chars.[i])
          (QCheck.int_range 0 (String.length cookie_value_chars - 1))))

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
      mk_ctx Method.Get "/" "" (headers [ ("cookie", prefix) ]) Body.empty
        Router.Params.empty
    in
    (match Extract.Cookies.string name ctx with
     | Ok v -> assert (v = value)
     | Error _ -> assert false);
    true

let%expect_test "set-cookie to Extract.Cookies round-trip" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"set-cookie round-trip"
       (QCheck.pair gen_cookie_name gen_cookie_value)
       check_set_cookie_roundtrip);
  [%expect {| |}]
