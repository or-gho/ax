type class_ = Informational | Success | Redirection | Client_error | Server_error
type t : value mod portable contended = { code : int; reason : string }

let make code reason =
  if code < 100 || code > 599 then None else Some { code; reason }

let reason_phrase = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 202 -> "Accepted"
  | 204 -> "No Content"
  | 301 -> "Moved Permanently"
  | 302 -> "Found"
  | 303 -> "See Other"
  | 307 -> "Temporary Redirect"
  | 308 -> "Permanent Redirect"
  | 400 -> "Bad Request"
  | 401 -> "Unauthorized"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 413 -> "Payload Too Large"
  | 422 -> "Unprocessable Entity"
  | 429 -> "Too Many Requests"
  | 500 -> "Internal Server Error"
  | 503 -> "Service Unavailable"
  | _ -> ""

let of_int code =
  if code < 100 || code > 599 then None else make code (reason_phrase code)

let[@zero_alloc] code s = s.code
let[@zero_alloc] reason s = s.reason
let to_int = code
let classify s = match s.code / 100 with 1 -> Informational | 2 -> Success | 3 -> Redirection | 4 -> Client_error | _ -> Server_error

let must code = match of_int code with Some s -> s | None -> assert false
let ok = must 200
let created = must 201
let accepted = must 202
let found = must 302
let see_other = must 303
let temporary_redirect = must 307
let permanent_redirect = must 308
let no_content = must 204
let bad_request = must 400
let unauthorized = must 401
let forbidden = must 403
let not_found = must 404
let method_not_allowed = must 405
let payload_too_large = must 413
let unprocessable_entity = must 422
let too_many_requests = must 429
let internal_error = must 500
let service_unavailable = must 503
let pp ppf s = Format.fprintf ppf "%d %s" s.code s.reason
let to_debug_string s = Printf.sprintf "Status.make %d %S" s.code s.reason
