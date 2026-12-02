type close_code =
  | Normal
  | Going_away
  | Protocol_error
  | Unsupported_data
  | Invalid_payload
  | Message_too_big
  | Internal_error
  | Custom of int

type message =
  | Text of string
  | Binary of string

type event =
  | Message of message
  | Ping of string
  | Pong of string
  | Close of (close_code * string) option

type limits =
  { max_frame_bytes : int
  ; max_message_bytes : int
  }

let default_limits =
  { max_frame_bytes = 1024 * 1024; max_message_bytes = 4 * 1024 * 1024 }
;;

let code_to_int = function
  | Normal -> 1000
  | Going_away -> 1001
  | Protocol_error -> 1002
  | Unsupported_data -> 1003
  | Invalid_payload -> 1007
  | Message_too_big -> 1009
  | Internal_error -> 1011
  | Custom n -> n
;;

(* RFC 6455 §7.4.1/§7.4.2 reserved set: 1004/1005/1006/1015 plus
   out-of-range values (< 1000, >= 5000). *)
let code_of_int n =
  if n < 1000 || n >= 5000 || n = 1004 || n = 1005 || n = 1006 || n = 1015
  then None
  else
    Some
      (match n with
       | 1000 -> Normal
       | 1001 -> Going_away
       | 1002 -> Protocol_error
       | 1003 -> Unsupported_data
       | 1007 -> Invalid_payload
       | 1009 -> Message_too_big
       | 1011 -> Internal_error
       | _ -> Custom n)
;;

let message_to_debug_string = function
  | Text s -> Printf.sprintf "Text %S" s
  | Binary s -> Printf.sprintf "Binary %d bytes" (String.length s)
;;

let event_to_debug_string = function
  | Message m -> "Message (" ^ message_to_debug_string m ^ ")"
  | Ping p -> Printf.sprintf "Ping %S" p
  | Pong p -> Printf.sprintf "Pong %S" p
  | Close None -> "Close None"
  | Close (Some (code, reason)) ->
    Printf.sprintf "Close (%d, %S)" (code_to_int code) reason
;;

let pp_event ppf ev = Format.pp_print_string ppf (event_to_debug_string ev)
