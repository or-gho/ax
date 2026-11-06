type t

val create : host:string -> port:int -> (t, Ax_types.Error.t) result
val port : t -> int
val accept : t -> (Unix.file_descr, Ax_types.Error.t) result
(** Blocks until a peer connects. Returns the connected descriptor; the
    caller owns it and must [Unix.close] it. Accept failure is [Io _]. *)
val close : t -> unit

(** Listener failures are I/O failures ([Ax_types.Error.Io]/[Internal]), never
    HTTP parse errors. Paired airlock: callee asserts the socket is bound
    before returning [Ok]; caller asserts [port] is in [1..65535]. *)
