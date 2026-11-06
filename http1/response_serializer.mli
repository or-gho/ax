val serialize : Ax_types.Response.t -> (Bytes.t, Ax_types.Error.t) result
val serialize_into : Ax_types.Response.t -> buf:Bytes.t -> off:int -> len:int -> (int, Ax_types.Error.t) result
(** [serialize_into] writes into the slice [buf[off..off+len)] and returns the
    number of bytes written. Preconditions: [0 <= off], [0 <= len],
    [off + len <= Bytes.length buf]. Postcondition: [0 <= written <= len] and,
    on success, the written region contains a complete response whose header
    block ends with ["\\r\\n\\r\\n"].
    Paired airlock: callee asserts the response satisfies framing invariants
    and the output slice bounds; caller ([io` connection]) asserts the written
    region begins with the HTTP status line before writing it to the socket. *)
