
@@ portable

type event : value mod portable = {
  data : string;
  event : string option;
  id : string option;
  retry_ms : int option;
}
(** A Server-Sent Events frame. [data] may contain newlines; it is split into
    consecutive [data:] fields. [event], [id], and [retry_ms] map to the
    optional [event:], [id:], and [retry:] SSE fields. *)

val event :
  ?event:string ->
  ?id:string ->
  ?retry_ms:int ->
  string ->
  event
(** Constructs an SSE event. Raises [Invalid_argument] if [event] or [id]
    contains ['\r'], ['\n'], or ['\x00'], or if [retry_ms < 0]. Multi-line
    [data] is safely split on ['\n'] (normalizing ["\r\n"] -> ['\n']) into
    consecutive ["data: <line>\n"] fields terminated by ["\n"]. *)

val format : event -> string
(** Formats [event] into a valid SSE frame ending with ["\n\n"]. *)

(** Constructor-style debug rendering for snapshot tests. *)
val to_debug_string : event -> string

val pp : Format.formatter -> event -> unit
