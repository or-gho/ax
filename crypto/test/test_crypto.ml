let () = Mirage_crypto_rng_unix.use_default ()

open Ax_core
open Ax_types

let key = "0123456789abcdef0123456789abcdef0123456789abcdef"
let secret = Ax_crypto.Signed_cookie.secret_of_string key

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

let ctx_with_cookie m cookie_pairs =
  let hdrs =
    match Headers.of_list [ "cookie", String.concat "; " cookie_pairs ] with
    | Ok h -> h
    | Error e -> failwith e
  in
  let req = Request.make m (Request.Target.make "/") Version.Http11 hdrs Body.empty in
  Context.create req Ax_router.Params.empty
;;

let ctx_with m hdrs =
  let req = Request.make m (Request.Target.make "/") Version.Http11 hdrs Body.empty in
  Context.create req Ax_router.Params.empty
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
  Context.create req Ax_router.Params.empty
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

(* ---------- Ax_crypto.Session ---------- *)

let session_secret = secret

let session_cookie_pair resp =
  match Headers.get_all (Response.headers resp) "set-cookie" with
  | [] -> None
  | h :: _ ->
    let prefix = "ax_session=" in
    if
      String.length h > String.length prefix
      && String.sub h 0 (String.length prefix) = prefix
    then (
      let rest =
        String.sub h (String.length prefix) (String.length h - String.length prefix)
      in
      let v =
        match String.index_opt rest ';' with
        | Some i -> String.sub rest 0 i
        | None -> rest
      in
      Some (String.trim v))
    else None
;;

let request_with_session_cookie value =
  let hdrs = Headers.of_list_exn [ "cookie", "ax_session=" ^ value ] in
  Request.make Method.Get (Request.Target.make "/") Version.Http11 hdrs Body.empty
;;

let%expect_test "session pure pipe: load, commit, clear" =
  let sess =
    Ax_crypto.Session.set "user" "ada" Ax_crypto.Session.empty
    |> Ax_crypto.Session.set "theme" "dark"
    |> Ax_crypto.Session.set "n" "42"
  in
  Printf.printf "pairs=%d\n" (List.length (Ax_crypto.Session.to_list sess));
  let resp = Ax_crypto.Session.commit ~secret:session_secret sess (Response.text "ok") in
  (match session_cookie_pair resp with
   | None -> print_endline "no-cookie"
   | Some v ->
     let req = request_with_session_cookie v in
     let back = Ax_crypto.Session.read ~secret:session_secret req in
     Printf.printf
       "read-back=%S\n"
       (String.concat "," (List.map fst (Ax_crypto.Session.to_list back)));
     Printf.printf
       "user=%s theme=%s\n"
       (match Ax_crypto.Session.get "user" back with
        | Some x -> x
        | None -> "?")
       (match Ax_crypto.Session.get "theme" back with
        | Some x -> x
        | None -> "?"));
  let cleared =
    Ax_crypto.Session.commit
      ~secret:session_secret
      Ax_crypto.Session.empty
      (Response.text "x")
  in
  Printf.printf
    "clear-cookie=%S\n"
    (match session_cookie_pair cleared with
     | Some v -> "emitted:" ^ v
     | None -> "none");
  let explicit_clear = Ax_crypto.Session.clear (Response.text "x") in
  Printf.printf
    "clear-fn=%S\n"
    (match Headers.get_all (Response.headers explicit_clear) "set-cookie" with
     | [] -> "none"
     | h :: _ -> h);
  [%expect
    {|
    pairs=3
    read-back="n,theme,user"
    user=ada theme=dark
    clear-cookie="emitted:"
    clear-fn="ax_session=; Path=/; Max-Age=0"
    |}]
;;

let%expect_test "session middleware: dirty-check, read-only, tamper" =
  let app =
    App.create ()
    |> App.get "/incr" (fun ctx ->
      let s = Ax_crypto.Session.from_context ctx in
      let n =
        match Ax_crypto.Session.get "n" s with
        | Some v -> int_of_string v
        | None -> 0
      in
      Ax_crypto.Session.update_context
        (fun s -> Ax_crypto.Session.set "n" (string_of_int (n + 1)) s)
        ctx;
      Response.text (string_of_int (n + 1)))
    |> App.get "/read" (fun ctx ->
      let s = Ax_crypto.Session.from_context ctx in
      Response.text
        (match Ax_crypto.Session.get "n" s with
         | Some v -> "n=" ^ v
         | None -> "none"))
    |> App.use (Ax_crypto.Session.middleware ~secret:session_secret ())
  in
  let c = Ax.Test.client app in
  let r1 = Ax.Test.get c "/incr" in
  let r2 = Ax.Test.get c "/incr" in
  let r3 = Ax.Test.get c "/read" in
  let set_cookie_count resp =
    List.length (Headers.get_all (Response.headers resp) "set-cookie")
  in
  Printf.printf
    "incr1-setcookies=%d incr2-setcookies=%d\n"
    (set_cookie_count r1)
    (set_cookie_count r2);
  Printf.printf "read-setcookies=%d (dirty-check: must be 0)\n" (set_cookie_count r3);
  Printf.printf
    "read-body=%S\n"
    (match Body.take (Response.body r3) with
     | Some s -> s
     | None -> "<taken>");
  (* tamper: flip one hex char of the session cookie value *)
  (match session_cookie_pair r2 with
   | None -> print_endline "tamper: no cookie"
   | Some v ->
     let bad =
       let flip c = if c = 'a' then 'b' else 'a' in
       String.make 1 (flip v.[0]) ^ String.sub v 1 (String.length v - 1)
     in
     let req = request_with_session_cookie bad in
     let back = Ax_crypto.Session.read ~secret:session_secret req in
     Printf.printf "tamper-empty=%b\n" (Ax_crypto.Session.to_list back = []));
  [%expect
    {|
    incr1-setcookies=1 incr2-setcookies=1
    read-setcookies=0 (dirty-check: must be 0)
    read-body="n=2"
    tamper-empty=true
    |}]
;;

(* ---------- QCheck: session codec round-trip + tamper ---------- *)

let gen_session_piece =
  QCheck.oneof_list
    [ ""
    ; " "
    ; ";"
    ; "="
    ; "\""
    ; "\r\n"
    ; "\x00"
    ; "a"
    ; "key"
    ; "v"
    ; "unterminated%"
    ; "longer-value-with-dashes_and.dots~"
    ]
;;

let gen_session_pairs =
  QCheck.list_size
    (QCheck.Gen.int_range 0 8)
    (QCheck.pair gen_session_piece gen_session_piece)
;;

let build_session pairs =
  List.fold_left
    (fun acc (k, v) -> Ax_crypto.Session.set k v acc)
    Ax_crypto.Session.empty
    pairs
;;

let%expect_test "session codec: commit/read round-trip and tamper" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"session codec round-trip"
       ~count:200
       gen_session_pairs
       (fun pairs ->
          let sess = build_session pairs in
          let resp =
            Ax_crypto.Session.commit ~secret:session_secret sess (Response.text "ok")
          in
          match session_cookie_pair resp with
          | None -> sess <> Ax_crypto.Session.empty (* empty emits clear cookie *)
          | Some v ->
            let req = request_with_session_cookie v in
            let back = Ax_crypto.Session.read ~secret:session_secret req in
            Ax_crypto.Session.to_list back = Ax_crypto.Session.to_list sess));
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"session tamper always empties"
       ~count:100
       (QCheck.pair gen_session_pairs gen_session_piece)
       (fun (pairs, _junk) ->
          let sess = build_session pairs in
          if sess = Ax_crypto.Session.empty
          then true
          else (
            let resp =
              Ax_crypto.Session.commit ~secret:session_secret sess (Response.text "ok")
            in
            match session_cookie_pair resp with
            | None -> false
            | Some v ->
              let flip c = if c = 'a' then 'b' else 'a' in
              let bad =
                String.make 1 (flip v.[0]) ^ String.sub v 1 (String.length v - 1)
              in
              let req = request_with_session_cookie bad in
              Ax_crypto.Session.read ~secret:session_secret req = Ax_crypto.Session.empty)));
  [%expect {||}]
;;

(* ---------- Csrf form helpers (F1/F8) ---------- *)

let form_ctx m cookie_value body_str =
  let pairs =
    [ "content-type", "application/x-www-form-urlencoded" ]
    @
    match cookie_value with
    | Some v -> [ "cookie", "ax_session=" ^ v ]
    | None -> []
  in
  let hdrs = Headers.of_list_exn pairs in
  let req =
    Request.make m (Request.Target.make "/") Version.Http11 hdrs (Body.of_string body_str)
  in
  Context.create req Ax_router.Params.empty
;;

let%expect_test "csrf form: session token, tamper, missing -> 403" =
  let mw = Ax_crypto.Csrf.make_form ~secret:session_secret () in
  let inner _ctx = Response.text "form-ok" in
  let tok, sess1 = Ax_crypto.Csrf.session_token Ax_crypto.Session.empty in
  let seed_resp =
    Ax_crypto.Session.commit ~secret:session_secret sess1 (Response.text "seed")
  in
  let cookie =
    match session_cookie_pair seed_resp with
    | Some v -> v
    | None -> failwith "seed commit emitted no cookie"
  in
  let get_resp = mw inner (form_ctx Method.Get (Some cookie) "") in
  let ok_resp = mw inner (form_ctx Method.Post (Some cookie) ("_csrf=" ^ tok)) in
  let bad_resp = mw inner (form_ctx Method.Post (Some cookie) "_csrf=deadbeef") in
  let miss_resp = mw inner (form_ctx Method.Post (Some cookie) "other=1") in
  let fresh_resp = mw inner (form_ctx Method.Get None "") in
  Printf.printf
    "get=%d get_set_cookie=%b ok=%d bad=%d miss=%d fresh_set_cookie=%b\n"
    (Status.code (Response.status get_resp))
    (session_cookie_pair get_resp <> None)
    (Status.code (Response.status ok_resp))
    (Status.code (Response.status bad_resp))
    (Status.code (Response.status miss_resp))
    (session_cookie_pair fresh_resp <> None);
  [%expect
    {| get=200 get_set_cookie=false ok=200 bad=403 miss=403 fresh_set_cookie=true |}]
;;

let%expect_test "csrf token/equal helpers" =
  let t1 = Ax_crypto.Csrf.token () in
  let t2 = Ax_crypto.Csrf.token () in
  Printf.printf
    "len=%d hex=%b uniq=%b eq_self=%b eq_other=%b empty=%b\n"
    (String.length t1)
    (String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) t1)
    (t1 <> t2)
    (Ax_crypto.Csrf.equal t1 t1)
    (Ax_crypto.Csrf.equal t1 t2)
    (Ax_crypto.Csrf.equal "" "");
  [%expect {| len=48 hex=true uniq=true eq_self=true eq_other=false empty=true |}]
;;

let check_csrf_equal (a, b) = Ax_crypto.Csrf.equal a b = (a = b)

let%expect_test "csrf equal agrees with structural equality" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"csrf equal"
       ~count:500
       (QCheck.pair QCheck.string QCheck.string)
       check_csrf_equal);
  [%expect {||}]
;;
