(** Validates an upgrade [Ax_types.Request.t] and returns either a
    [101 Switching Protocols] response wired to [handler] — invoked with
    a [Conn.conn] once the response head has been flushed — or a plain
    error response: [400 Bad Request] on handshake failure,
    [426 Upgrade Required] (with [Sec-WebSocket-Version: 13]) when the
    client's version is not 13.

    [?subprotocols] is the server's supported protocol list: the first
    client-offered token that appears in it is echoed via
    [Sec-WebSocket-Protocol]; a client offer with no intersection fails
    with [400]. *)
val upgrade
  :  ?limits:Types.limits
  -> ?subprotocols:string list
  -> (Conn.conn -> unit)
  -> Ax_types.Request.t
  -> Ax_types.Response.t
