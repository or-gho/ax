let token_bytes = 24

let hex_encode s =
  String.init
    (String.length s * 2)
    (fun i ->
       let c = Char.code (String.get s (i / 2)) in
       let v = if i land 1 = 0 then c lsr 4 else c land 0x0f in
       Char.chr (if v < 10 then Char.code '0' + v else Char.code 'a' + v - 10))
;;

let new_token () = hex_encode (Mirage_crypto_rng.generate token_bytes)

let constant_time_eq a b =
  Digestif.SHA256.equal
    (Digestif.SHA256.digest_string a)
    (Digestif.SHA256.digest_string b)
;;

let cookie_value ctx name =
  match Ax.Extract.Cookies.string_opt name ctx with
  | Ok (Some v) -> Some v
  | _ -> None
;;

let make ?cookie_name ?header_name () =
  let cn = Option.value ~default:"csrf_token" cookie_name in
  let hn = Option.value ~default:"x-csrf-token" header_name in
  fun inner ctx ->
    let m = Ax.Request.method_ (Ax.Context.request ctx) in
    match m with
    | Ax.Method.Get | Ax.Method.Head | Ax.Method.Options ->
      (match cookie_value ctx cn with
       | Some _ -> inner ctx
       | None ->
         let token = new_token () in
         let resp = inner ctx in
         Ax.Types.Response.with_header
           "set-cookie"
           (Printf.sprintf "%s=%s; Path=/; HttpOnly; SameSite=Lax" cn token)
           resp)
    | _ ->
      let cookie_tok = cookie_value ctx cn in
      let header_tok = Ax.Context.header ctx hn in
      (match cookie_tok, header_tok with
       | Some c, Some h when c <> "" && h <> "" && constant_time_eq c h -> inner ctx
       | _ -> Ax.Types.Response.text ~status:Ax.Types.Status.forbidden "forbidden")
;;

(* ---------- Form-friendly + standalone token helpers ---------- *)

let equal = constant_time_eq

let token () =
  match
    try Some (new_token ()) with
    | Mirage_crypto_rng.Unseeded_generator | Mirage_crypto_rng.No_default_generator ->
      None
  with
  | Some t -> t
  | None ->
    Mirage_crypto_rng_unix.use_default ();
    new_token ()
;;

let session_token ?(session_key = "csrf_token") session =
  match Session.get session_key session with
  | Some t when t <> "" -> t, session
  | _ ->
    let t = token () in
    t, Session.set session_key t session
;;

let verify_form ?(field_name = "_csrf") ?(session_key = "csrf_token") session ctx =
  match Session.get session_key session with
  | Some expected when expected <> "" ->
    (match Ax.Extract.run (Ax.Extract.Form.string_opt field_name) ctx with
     | Ok (Some got) -> constant_time_eq expected got
     | _ -> false)
  | _ -> false
;;

let make_form ?(field_name = "_csrf") ?(session_key = "csrf_token") ~secret () =
  fun inner ctx ->
  let m = Ax.Request.method_ (Ax.Context.request ctx) in
  match m with
  | Ax.Method.Get | Ax.Method.Head | Ax.Method.Options ->
    let session = Session.load ~secret ctx in
    let had_token = Session.get session_key session <> None in
    let _, session = session_token ~session_key session in
    let resp = inner ctx in
    if had_token then resp else Session.commit ~secret session resp
  | _ ->
    let session = Session.load ~secret ctx in
    if verify_form ~field_name ~session_key session ctx
    then inner ctx
    else Ax.Types.Response.text ~status:Ax.Types.Status.forbidden "forbidden"
;;
