(** Wall-clock seconds since the Unix epoch via [clock_gettime
    (CLOCK_REALTIME_COARSE)] on Linux (vDSO, ~ns, zero allocation) and
    [time] elsewhere. [@@noalloc]: safe on hot paths. *)
val epoch_seconds : unit -> int

(** Vectored non-blocking write of the first [count] entries of the
    parallel [datas]/[offs]/[lens] slice arrays, in order (at most 64
    per call; loop for longer pending lists). Returns bytes written,
    [0] when every slice is empty, [-1] on [EAGAIN]/[EWOULDBLOCK]
    (zero-allocation backpressure), and raises [Unix.Unix_error] on
    fatal errors ([EPIPE], [ECONNRESET], ...). Slice bounds are
    validated in C. POSIX uses a single [writev(2)]; Windows falls back
    to [send] on the first non-empty slice (callers must re-issue for
    remainders). Read-only slices may alias immutable strings via
    [Bytes.unsafe_of_string]. Five arguments — the native/bytecode FFI
    cutoff — so no bytecode wrapper is required. *)
val writev_arrays : Unix.file_descr -> bytes array -> int array -> int array -> int -> int
