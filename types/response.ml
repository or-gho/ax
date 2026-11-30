type t : value mod portable = { version : Version.t; status : Status.t; headers : Headers.t; body : Body.t }

let make ?version status headers body =
  { version = (match version with Some v -> v | None -> Http11); status; headers; body }

let version t = t.version
let status t = t.status
let status_code t = Status.code t.status
let headers t = t.headers
let body t = t.body

let with_content_type headers content_type =
  if Headers.get headers "content-type" <> None then headers
  else
    match Headers.add "content-type" content_type headers with
    | Ok h -> h
    | Error _ -> assert false (* constant name/value pairs always validate *)

let empty_headers () =
  match Headers.of_list [] with
  | Ok h -> h
  | Error _ -> assert false

let respond ?status ?headers content_type body =
  let s = match status with Some s -> s | None -> Status.ok in
  let h = match headers with Some h -> h | None -> empty_headers () in
  make s (with_content_type h content_type) (Body.of_bytes body)

let text ?status ?headers body =
  respond ?status ?headers "text/plain; charset=utf-8" body

let html ?status ?headers body =
  respond ?status ?headers "text/html; charset=utf-8" body

let json ?status ?headers body =
  respond ?status ?headers "application/json; charset=utf-8" body

let with_header name value t =
  let h =
    match Headers.add name value t.headers with
    | Ok h -> h
    | Error msg -> invalid_arg ("Response.with_header: " ^ msg)
  in
  make ~version:t.version t.status h t.body

let with_status status t = make ~version:t.version status t.headers t.body

let with_cookie cookie t =
  let value = Cookie.to_set_cookie_header cookie in
  let headers =
    match Headers.add "set-cookie" value t.headers with
    | Ok h -> h
    | Error msg -> invalid_arg ("Response.with_cookie: " ^ msg)
  in
  assert (Headers.mem headers "set-cookie");
  make ~version:t.version t.status headers t.body

let clear_cookie ?path ?domain name t =
  with_cookie (Cookie.clearing ?path ?domain name) t

let redirect ?status location =
  assert (location <> "");
  let s = match status with Some s -> s | None -> Status.found in
  assert (Status.code s >= 300 && Status.code s <= 399);
  with_header "location" location (make s (empty_headers ()) (Body.of_bytes ""))

let to_debug_string t =
  Printf.sprintf "Response.make ~version:%s %s %s %s"
    (Version.to_debug_string t.version) (Status.to_debug_string t.status)
    (Headers.to_debug_string t.headers) (Body.to_debug_string t.body)
let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
