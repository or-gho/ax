type t =
  | Http10
  | Http11

let to_string = function
  | Http10 -> "HTTP/1.0"
  | Http11 -> "HTTP/1.1"
;;

let pp ppf v = Format.pp_print_string ppf (to_string v)

let to_debug_string = function
  | Http10 -> "Version.Http10"
  | Http11 -> "Version.Http11"
;;
