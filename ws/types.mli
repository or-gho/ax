type close_code =
  | Normal
  | Going_away
  | Protocol_error
  | Unsupported_data
  | Invalid_payload
  | Message_too_big
  | Internal_error
  | Custom of int

(** RFC 6455 §7.4 status codes; [Custom n] carries codes outside the named
    set (3000-4999 private use, 1012-1014, 1016-2999 unassigned-but-valid). *)

type message =
  | Text of string
  | Binary of string

(** [Text] payloads are guaranteed valid UTF-8 by the decoder; [Binary]
    payloads are opaque byte strings. *)

type event =
  | Message of message
  | Ping of string
  | Pong of string
  | Close of (close_code * string) option

(** [Close None] is an empty close payload; [Close (Some (code, reason))]
    carries the status code and UTF-8 reason. *)

type limits =
  { max_frame_bytes : int
  ; max_message_bytes : int
  }

val default_limits : limits

(** 1 MiB per frame, 4 MiB per reassembled message. *)

(** Wire value of a close code (1000-1011 named, [Custom n] passthrough). *)
val code_to_int : close_code -> int

(** Inverse of [code_to_int] for wire values: returns [None] for
    out-of-range codes (< 1000, >= 5000) and reserved codes
    (1004, 1005, 1006, 1015). *)
val code_of_int : int -> close_code option

val message_to_debug_string : message -> string
val event_to_debug_string : event -> string
val pp_event : Format.formatter -> event -> unit
