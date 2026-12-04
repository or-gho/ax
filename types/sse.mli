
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

module Parser : sig
  type t

  (** Incremental WHATWG Server-Sent Events parser.
      [feed t s] appends [s] to the pending buffer, extracts every
      complete line (terminated by ['\n'], ['\r\n'], or a lone ['\r'] —
      a trailing ['\r'] is held until the next feed disambiguates CRLF),
      and returns the events completed by blank-line dispatch, in wire
      order. Field semantics: an optional single space after [':'] is
      stripped, consecutive [data:] lines join with ['\n'], lines
      starting with [':'] are comments, unknown fields are ignored,
      [id] values containing [NUL] are ignored, and [retry] is accepted
      only when all digits. A block with no [data:] field dispatches
      nothing. [event]/[id]/[retry_ms] are scoped to their block (the
      spec's persistent last-event-ID buffer is not modeled).
      [flush t] treats the remaining buffer as a final line and
      dispatches a trailing block that never saw its blank line. *)
  val create : unit -> t

  (** Feed a chunk of the event stream; returns newly dispatched events. *)
  val feed : t -> string -> event list

  (** End-of-stream: process the final partial line and dispatch any
      pending block. Subsequent feeds see an empty stream. *)
  val flush : t -> event list
end
