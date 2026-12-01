let () = Mirage_crypto_rng_unix.use_default ()

open Core
open Ax_types

let key = "0123456789abcdef0123456789abcdef0123456789abcdef"
let secret = Ax_crypto.Signed_cookie.secret_of_string key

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
;;

let show f r =
  match r with
  | Ok v -> Printf.sprintf "Ok(%s)" (f v)
  | Error e -> Printf.sprintf "Error(%s)" (err_str e)
;;

let ctx_with_cookie m cookie_pairs =
  let hdrs =
    match Headers.of_list [ "cookie", String.concat "; " cookie_pairs ] with
    | Ok h -> h
    | Error e -> failwith e
  in
  let req = Request.make m (Request.Target.make "/") Version.Http11 hdrs Body.empty in
  Context.create req Router.Params.empty
;;

let ctx_with m hdrs =
  let req = Request.make m (Request.Target.make "/") Version.Http11 hdrs Body.empty in
  Context.create req Router.Params.empty
;;

let%expect_test "signed cookie: sign, verify, tamper, extract" =
  let signed = Ax_crypto.Signed_cookie.sign secret "user-42" in
  let tampered = String.sub signed 0 (String.length signed - 2) ^ "ff" in
  let ctx_ok = ctx_with_cookie Method.Get [ "session=" ^ signed ] in
  let ctx_bad = ctx_with_cookie Method.Get [ "session=" ^ tampered ] in
  print_endline
    (Printf.sprintf
       "%s\n%s\n%s\n%s"
       (show (fun s -> string_of_int (String.length s) ^ " chars") (Ok signed))
       (show
          (function
            | Some v -> "Some " ^ v
            | None -> "None")
          (Ok (Ax_crypto.Signed_cookie.verify secret signed)))
       (show
          (function
            | Some v -> "Some " ^ v
            | None -> "None")
          (Ok (Ax_crypto.Signed_cookie.verify secret tampered)))
       (show (fun s -> s) (Ax_crypto.Signed_cookie.extract ~secret "session" ctx_ok)
        ^ " | "
        ^ show (fun s -> s) (Ax_crypto.Signed_cookie.extract ~secret "session" ctx_bad)));
  [%expect
    {|
    Ok(72 chars)
    Ok(Some user-42)
    Ok(None)
    Ok(user-42) | Error(Invalid_format(cookies,session,valid signature,"user-42.b3a3dfb3850841b222a320ea2dffa2d90ba088e3badfcedc716609e7e394f5ff"))
    |}]
;;

let%expect_test "secret_of_string rejects short keys" =
  print_endline
    (try
       ignore (Ax_crypto.Signed_cookie.secret_of_string "short");
       "no exception"
     with
     | Invalid_argument _ -> "Invalid_argument");
  [%expect {| Invalid_argument |}]
;;

(* ---------- CSRF ---------- *)

let csrf_ctx m cookie token_header =
  let pairs =
    match cookie with
    | Some c -> [ "cookie", "csrf_token=" ^ c ]
    | None -> []
  in
  let pairs =
    match token_header with
    | Some h -> ("x-csrf-token", h) :: pairs
    | None -> pairs
  in
  let hdrs =
    match Headers.of_list pairs with
    | Ok h -> h
    | Error e -> failwith e
  in
  let req = Request.make m (Request.Target.make "/") Version.Http11 hdrs Body.empty in
  Context.create req Router.Params.empty
;;

let inner_counted n =
  fun _ctx ->
  incr n;
  Response.text "ok"
;;

let header_pairs resp = Headers.get_all (Response.headers resp) "set-cookie"

let%expect_test "csrf: GET issues token cookie; POST gate" =
  let n = ref 0 in
  let mw = Ax_crypto.Csrf.make () in
  let get_resp = mw (inner_counted n) (csrf_ctx Method.Get None None) in
  let cookies = header_pairs get_resp in
  let post_missing = mw (inner_counted n) (csrf_ctx Method.Post None None) in
  let post_bad = mw (inner_counted n) (csrf_ctx Method.Post (Some "aaa") (Some "bbb")) in
  let token =
    match cookies with
    | c :: _ ->
      let semi =
        try String.index c ';' with
        | Not_found -> String.length c
      in
      String.sub c 11 (semi - 11)
    | [] -> "?"
  in
  let post_ok = mw (inner_counted n) (csrf_ctx Method.Post (Some token) (Some token)) in
  print_endline
    (Printf.sprintf
       "get_status=%d set_cookie=%d post_missing=%d post_bad=%d post_ok=%d inner=%d"
       (Status.code (Response.status get_resp))
       (List.length cookies)
       (Status.code (Response.status post_missing))
       (Status.code (Response.status post_bad))
       (Status.code (Response.status post_ok))
       !n);
  [%expect
    {| get_status=200 set_cookie=1 post_missing=403 post_bad=403 post_ok=200 inner=2 |}]
;;

(* ---------- QCheck ---------- *)

let alphabet = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"

let gen_token =
  QCheck.map
    (fun i ->
       String.init
         ((i land 15) + 1)
         (fun j -> String.get alphabet ((i lsr (j + 1)) mod 62)))
    (QCheck.map (fun i -> i land max_int) QCheck.int)
;;

let check_tamper signed i =
  let pos = i mod String.length signed in
  let c = Char.code (String.get signed pos) in
  let flipped = Char.chr (c lxor 0x01 land 0xFF) in
  let tampered =
    String.sub signed 0 pos
    ^ String.make 1 flipped
    ^ String.sub signed (pos + 1) (String.length signed - pos - 1)
  in
  assert (Ax_crypto.Signed_cookie.verify secret tampered = None);
  true
;;

let%expect_test "signature tamper resistance: any single-byte flip fails" =
  let signed = Ax_crypto.Signed_cookie.sign secret "payload" in
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"tamper"
       (QCheck.int_range 0 (String.length signed - 1))
       (check_tamper signed));
  [%expect {| |}]
;;

let check_csrf_gate cookie header =
  let n = ref 0 in
  let mw = Ax_crypto.Csrf.make () in
  let resp = mw (inner_counted n) (csrf_ctx Method.Post cookie header) in
  (match cookie, header with
   | Some c, Some h when c <> "" && h <> "" && c = h ->
     assert (Status.code (Response.status resp) = 200)
   | _ -> assert (Status.code (Response.status resp) = 403));
  true
;;

let%expect_test "csrf gate: mismatched/missing tokens never reach inner" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"csrf gate"
       (QCheck.pair (QCheck.option gen_token) (QCheck.option gen_token))
       (fun (c, h) ->
          match c, h with
          | Some a, Some b when a = b -> true (* matching pair allowed *)
          | _ -> check_csrf_gate c h));
  [%expect {| |}]
;;
