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
