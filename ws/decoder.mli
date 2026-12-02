type t

(** [create ~limits ~require_mask ()] builds an incremental frame decoder.
    [require_mask] defaults to [true] (server side, RFC 6455 §5.1: client
    frames MUST be masked); pass [false] to decode server frames. *)
val create : ?limits:Types.limits -> ?require_mask:bool -> unit -> t

(** [feed t buf ~off ~len] consumes [buf[off..off+len)] and returns every
    complete [Types.event] decoded, in wire order.

    Postcondition on [Ok events]: every returned event corresponds to a
    fully-consumed frame; partial frames remain buffered internally.
    On [Error (code, reason)] the decoder is latched failed — subsequent
    feeds return the same error — and the connection should be closed
    with a Close frame carrying [code].

    Enforced invariants (all checked before payload allocation):
    - non-zero RSV1-3 bits and reserved opcodes -> [Protocol_error];
    - mask-bit violations -> [Protocol_error];
    - non-minimal 16/64-bit lengths, 64-bit MSB set, or lengths past
      [Sys.max_int] -> [Protocol_error];
    - control frames must be unfragmented ([FIN]) and <= 125 bytes ->
      [Protocol_error];
    - interleaved data frames during fragmentation, or orphan
      continuations -> [Protocol_error];
    - frame/message size limits -> [Message_too_big];
    - invalid UTF-8 in Text messages and Close reasons ->
      [Invalid_payload]. *)
val feed
  :  t
  -> bytes
  -> off:int
  -> len:int
  -> (Types.event list, Types.close_code * string) result
