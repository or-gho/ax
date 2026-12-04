type upgrade_transport =
  { read : bytes -> int -> int -> int
  ; write : string -> unit
  ; close : unit -> unit
  }

type t =
  { version : Version.t
  ; status : Status.t
  ; headers : Headers.t
  ; body : Body.t
  ; upgrade : (upgrade_transport -> unit) option
  }

let make ?version status headers body =
  { version =
      (match version with
       | Some v -> v
       | None -> Http11)
  ; status
  ; headers
  ; body
  ; upgrade = None
  }
;;

let[@zero_alloc] version t = t.version
let[@zero_alloc] status t = t.status
let status_code t = Status.code t.status
let[@zero_alloc] headers t = t.headers
let[@zero_alloc] body t = t.body

let with_header_if_absent name value headers =
  if Headers.mem headers name
  then headers
  else (
    match Headers.add name value headers with
    | Ok h -> h
    | Error _ -> headers)
;;

let with_content_type headers content_type =
  with_header_if_absent "content-type" content_type headers
;;

let empty_headers () =
  match Headers.of_list [] with
  | Ok h -> h
  | Error _ -> assert false
;;

let respond ?status ?headers content_type body =
  let s =
    match status with
    | Some s -> s
    | None -> Status.ok
  in
  let h =
    match headers with
    | Some h -> h
    | None -> empty_headers ()
  in
  make s (with_content_type h content_type) (Body.of_string body)
;;

let text ?status ?headers body = respond ?status ?headers "text/plain; charset=utf-8" body
let html ?status ?headers body = respond ?status ?headers "text/html; charset=utf-8" body

let html_document ?status ?headers body =
  let doc =
    if
      (String.length body >= 15 && String.sub body 0 15 = "<!DOCTYPE html>")
      || (String.length body >= 14 && String.sub body 0 14 = "<!doctype html>")
    then body
    else "<!DOCTYPE html>\n" ^ body
  in
  html ?status ?headers doc
;;

let json ?status ?headers body =
  respond ?status ?headers "application/json; charset=utf-8" body
;;

let with_header name value t =
  let h =
    match Headers.add name value t.headers with
    | Ok h -> h
    | Error msg -> invalid_arg ("Response.with_header: " ^ msg)
  in
  { t with headers = h }
;;

let with_status status t = { t with status }

let with_cookie cookie t =
  let value = Cookie.to_set_cookie_header cookie in
  let headers =
    match Headers.add "set-cookie" value t.headers with
    | Ok h -> h
    | Error msg -> invalid_arg ("Response.with_cookie: " ^ msg)
  in
  assert (Headers.mem headers "set-cookie");
  { t with headers }
;;

let with_upgrade fn t = { t with upgrade = Some fn }
let upgrade_handler t = t.upgrade
let clear_cookie ?path ?domain name t = with_cookie (Cookie.clearing ?path ?domain name) t

let stream ?status ?headers ?content_type pull =
  let s =
    match status with
    | Some s -> s
    | None -> Status.ok
  in
  let h =
    match headers with
    | Some h -> h
    | None -> empty_headers ()
  in
  let ct =
    match content_type with
    | Some c -> c
    | None -> "application/octet-stream"
  in
  make s (with_content_type h ct) (Body.of_stream (fun () -> Ok (pull ())))
;;

let sse ?status ?headers events =
  let s =
    match status with
    | Some s -> s
    | None -> Status.ok
  in
  let h =
    match headers with
    | Some h -> h
    | None -> empty_headers ()
  in
  let h = with_content_type h "text/event-stream; charset=utf-8" in
  let h = with_header_if_absent "cache-control" "no-cache" h in
  let h = with_header_if_absent "x-accel-buffering" "no" h in
  make s h (Body.of_seq (Seq.map Sse.format events))
;;

let redirect ?status location =
  assert (location <> "");
  let s =
    match status with
    | Some s -> s
    | None -> Status.found
  in
  assert (Status.code s >= 300 && Status.code s <= 399);
  with_header "location" location (make s (empty_headers ()) (Body.of_string ""))
;;

let to_debug_string t =
  Printf.sprintf
    "Response.make ~version:%s %s %s %s%s"
    (Version.to_debug_string t.version)
    (Status.to_debug_string t.status)
    (Headers.to_debug_string t.headers)
    (Body.to_debug_string t.body)
    (if t.upgrade = None then "" else " ~upgrade")
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
