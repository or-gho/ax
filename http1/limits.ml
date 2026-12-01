type t =
  { max_request_line_bytes : int
  ; max_header_count : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  }

let default =
  { max_request_line_bytes = 8192
  ; max_header_count = 128
  ; max_header_bytes = 16384
  ; max_body_bytes = 1048576
  }
;;

let validate limits =
  if
    limits.max_request_line_bytes <= 0
    || limits.max_header_count <= 0
    || limits.max_header_bytes <= 0
    || limits.max_body_bytes < 0
  then Error "limits must be positive (max_body_bytes may be 0)"
  else Ok limits
;;

let malformed message = Some (Ax_types.Error.Malformed_request { message })

let check_request_line limits bytes =
  if bytes > limits.max_request_line_bytes
  then malformed "request line too long"
  else None
;;

let check_header_count limits count =
  if count > limits.max_header_count then malformed "too many headers" else None
;;

let check_header_bytes limits bytes =
  if bytes > limits.max_header_bytes then malformed "header block too large" else None
;;

let check_body limits observed declared =
  if observed > limits.max_body_bytes
  then Some (Ax_types.Error.Body_too_large { limit = limits.max_body_bytes; declared })
  else None
;;
