type t

(** [create capacity] allocates a fixed-capacity FIFO byte buffer.
    Precondition: [capacity > 0]. Postcondition: [length t = 0] and
    [writable t = capacity t]. Paired airlock: callee asserts the capacity
    invariant on every operation; callers must not assume unbounded growth. *)
val create : int -> t

val capacity : t -> int

(** Readable (unconsumed) byte count. *)
val length : t -> int

(** Returns a readable byte by offset [i], without copying. *)
val get : t -> int -> char

(** Free byte count: [capacity t - length t]. Invariant:
    [length t + writable t = capacity t] at every observation point. *)
val writable : t -> int

(** Appends up to [len] bytes from [buf[off..off+len)] after compacting.
    Returns the number of bytes written ([0 <= written <= len]); a short write
    means the buffer is full and the caller must drain before retrying.
    Paired airlock: callee asserts [0 <= off], [0 <= len],
    [off + len <= Bytes.length buf]; caller asserts the same slice bounds. *)
val write : t -> bytes -> off:int -> len:int -> int

(** Copies up to [len] readable bytes into [buf[off..)] WITHOUT consuming.
    Returns the number of bytes copied. Same slice-bounds airlock as [write]. *)
val read : t -> bytes -> off:int -> len:int -> int

(** Drops the first [n] readable bytes. Precondition: [0 <= n <= length t]. *)
val consume : t -> int -> unit

(** Moves the readable region to the front, reclaiming head room. *)
val compact : t -> unit

(** Snapshot of the readable region as a fresh [Bytes.t]. *)
val to_bytes : t -> Bytes.t

val clear : t -> unit
