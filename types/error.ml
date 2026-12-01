type t =
  | Malformed_request of { message : string }
  | Body_too_large of
      { limit : int
      ; declared : int option
      }
  | Timeout of { message : string }
  | Io of { message : string }
  | Internal of { message : string }

let kind = function
  | Malformed_request _ -> "malformed_request"
  | Body_too_large _ -> "body_too_large"
  | Timeout _ -> "timeout"
  | Io _ -> "io"
  | Internal _ -> "internal"
;;

let message = function
  | Malformed_request { message } -> message
  | Body_too_large { limit; declared } ->
    Printf.sprintf
      "body too large: limit=%d declared=%s"
      limit
      (match declared with
       | Some d -> string_of_int d
       | None -> "unknown")
  | Timeout { message } -> message
  | Io { message } -> message
  | Internal { message } -> message
;;

let to_debug_string = function
  | Malformed_request { message } ->
    Printf.sprintf "Malformed_request { message = %S }" message
  | Body_too_large { limit; declared } ->
    Printf.sprintf
      "Body_too_large { limit = %d; declared = %s }"
      limit
      (match declared with
       | Some d -> string_of_int d
       | None -> "None")
  | Timeout { message } -> Printf.sprintf "Timeout { message = %S }" message
  | Io { message } -> Printf.sprintf "Io { message = %S }" message
  | Internal { message } -> Printf.sprintf "Internal { message = %S }" message
;;

let pp ppf e = Format.pp_print_string ppf (to_debug_string e)
