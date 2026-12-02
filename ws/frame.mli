(** Server-side frame encoder (RFC 6455 §5.2): emitted frames are never
    masked ([MASK] bit clear) and always carry [FIN] for unfragmented
    messages. *)

(** Writes one frame into [buf] starting at [off] and returns the number
    of bytes written. Precondition: [off + needed <= Bytes.length buf];
    [opcode] must be in [0..15]. Postcondition: the first payload byte
    lands at [off + written - String.length payload] and the MASK bit
    (byte 1, 0x80) is always clear. *)
val encode_into : opcode:int -> fin:bool -> payload:string -> bytes -> off:int -> int

val encode_text : string -> string
val encode_binary : string -> string
val encode_ping : ?payload:string -> unit -> string
val encode_pong : ?payload:string -> unit -> string

(** [encode_close ()] emits an empty close payload; [~code] adds the
    two-byte status, [~reason] the UTF-8 reason (callers keep it <= 123
    bytes per RFC 6455 §5.5). *)
val encode_close : ?code:Types.close_code -> ?reason:string -> unit -> string

(** Test helper producing a client-style MASKed frame. [mask] packs its
    four key bytes little-endian (byte k at bits 8k..8k+7) and defaults
    to a fixed nonzero value so tests stay deterministic. *)
val encode_masked_client_frame
  :  opcode:int
  -> fin:bool
  -> payload:string
  -> ?mask:int
  -> unit
  -> string
