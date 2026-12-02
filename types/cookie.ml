type same_site =
  | Strict
  | Lax
  | None_

type t =
  { name : string
  ; value : string
  ; path : string option
  ; domain : string option
  ; max_age : int option
  ; secure : bool
  ; http_only : bool
  ; same_site : same_site option
  }

(* RFC 6265 cookie-name is an RFC 2616 token: visible ASCII excluding CTLs
   and separators — the same alphabet [Headers] accepts for header names. *)
let is_token_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || String.contains "!#$%&'*+-.^_`|~" c
;;

let valid_name s =
  let rec go i = i >= String.length s || (is_token_char s.[i] && go (i + 1)) in
  String.length s > 0 && go 0
;;

(* Cookie values and attribute strings must not carry CTLs or ';' (which
   would let a value smuggle extra attributes / header lines). *)
let valid_field s =
  let rec go i =
    if i >= String.length s
    then true
    else (
      let c = Char.code s.[i] in
      c >= 32 && c <> 127 && s.[i] <> ';' && go (i + 1))
  in
  go 0
;;

let same_site_string = function
  | Strict -> "Strict"
  | Lax -> "Lax"
  | None_ -> "None"
;;

let validate name value path domain same_site secure =
  if not (valid_name name)
  then Error (Printf.sprintf "invalid cookie name %S" name)
  else if not (valid_field value)
  then Error (Printf.sprintf "invalid cookie value %S" value)
  else (
    match path with
    | Some p when not (valid_field p) -> Error (Printf.sprintf "invalid cookie path %S" p)
    | _ ->
      (match domain with
       | Some d when not (valid_field d) ->
         Error (Printf.sprintf "invalid cookie domain %S" d)
       | _ ->
         if same_site = Some None_ && not secure
         then Error "SameSite=None requires Secure"
         else Ok ()))
;;

let make ?path ?domain ?max_age ?secure ?http_only ?same_site name value =
  let secure = Option.value secure ~default:false in
  let http_only = Option.value http_only ~default:false in
  match validate name value path domain same_site secure with
  | Error e -> Error e
  | Ok () -> Ok { name; value; path; domain; max_age; secure; http_only; same_site }
;;

let make_exn ?path ?domain ?max_age ?secure ?http_only ?same_site name value =
  match make ?path ?domain ?max_age ?secure ?http_only ?same_site name value with
  | Ok t -> t
  | Error msg -> invalid_arg msg
;;

let session ?path ?domain ?max_age ?secure ?same_site name value =
  match
    make
      ?path:(Some (Option.value path ~default:"/"))
      ?domain
      ?max_age
      ?secure
      ?http_only:(Some true)
      ?same_site:(Some (Option.value same_site ~default:Lax))
      name
      value
  with
  | Ok t -> t
  | Error msg -> invalid_arg msg
;;

let clearing ?path ?domain name =
  match
    make ?path:(Some (Option.value path ~default:"/")) ?domain ?max_age:(Some 0) name ""
  with
  | Ok t -> t
  | Error msg -> invalid_arg msg
;;

let name t = t.name
let value t = t.value

let to_set_cookie_header t =
  let b = Buffer.create 64 in
  Buffer.add_string b t.name;
  Buffer.add_char b '=';
  Buffer.add_string b t.value;
  (match t.path with
   | Some p ->
     Buffer.add_string b "; Path=";
     Buffer.add_string b p
   | None -> ());
  (match t.domain with
   | Some d ->
     Buffer.add_string b "; Domain=";
     Buffer.add_string b d
   | None -> ());
  (match t.max_age with
   | Some n ->
     Buffer.add_string b "; Max-Age=";
     Buffer.add_string b (string_of_int n)
   | None -> ());
  if t.secure then Buffer.add_string b "; Secure";
  if t.http_only then Buffer.add_string b "; HttpOnly";
  (match t.same_site with
   | Some s ->
     Buffer.add_string b "; SameSite=";
     Buffer.add_string b (same_site_string s)
   | None -> ());
  let s = Buffer.contents b in
  assert (String.length s > 0);
  assert (not (String.exists (fun c -> c = '\r' || c = '\n' || c = '\x00') s));
  s
;;

let dbg_str = function
  | Some s -> Printf.sprintf "Some %S" s
  | None -> "None"
;;

let to_debug_string t =
  Printf.sprintf
    "Cookie.make ~name:%S ~value:%S ~path:%s ~domain:%s ~max_age:%s ~secure:%b \
     ~http_only:%b ~same_site:%s"
    t.name
    t.value
    (dbg_str t.path)
    (dbg_str t.domain)
    (match t.max_age with
     | Some n -> string_of_int n
     | None -> "None")
    t.secure
    t.http_only
    (match t.same_site with
     | Some s -> same_site_string s
     | None -> "None")
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
