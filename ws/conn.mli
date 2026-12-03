type conn

(** Builds a session over a transport (typically supplied by
    [Ax_types.Response.upgrade_handler] after the 101 response is
    flushed). Server-side decoders require masked client frames.
    [limits] defaults to [Types.default_limits]. *)
val of_transport : ?limits:Types.limits -> Ax_types.Response.upgrade_transport -> conn

(** Sends a single unfragmented Text message. [Error] once the connection
    is closed or the peer completed the close handshake. *)
val send_text : string -> conn -> (unit, string) result

(** Sends a single unfragmented Binary message. Same error contract as
    [send_text]. *)
val send_binary : string -> conn -> (unit, string) result

(** Sends a Ping control frame ([payload] <= 125 bytes). *)
val ping : ?payload:string -> conn -> (unit, string) result

(** Sends a Close frame and marks the session closing; subsequent
    [send_*] calls return [Error] and [recv] returns [None]. The
    transport itself is closed by the surrounding upgrade runner. *)
val close : ?code:Types.close_code -> ?reason:string -> conn -> unit

(** Returns the next decoded [Types.event], or [None] on EOF, after the
    local [close], or once the peer's Close has been answered.

    Side effects: incoming [Ping] is answered with [Pong] automatically
    (the [Ping] event is still returned); an incoming [Close] is echoed
    once with a matching Close frame, yielded as [Some (Close _)], and
    every later call returns [None]. A transport-level shutdown request
    (read = -1) sends [Close Going_away] before returning [None]. *)
val recv : conn -> Types.event option
