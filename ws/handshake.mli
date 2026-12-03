(** RFC 6455 opening-handshake validation and 101 response construction.
    Pure OCaml — no I/O, no sockets. *)

(** [Sec-WebSocket-Accept] value: Base64(SHA1(key ^ GUID)) per RFC 6455
    §4.2.4. [key] is the raw [Sec-WebSocket-Key] header string. *)
val accept_key : string -> string

type validation =
  | Accept of string
  (** [Accept accept] — [accept] is the [Sec-WebSocket-Accept] value. *)
  | Bad_request of string (** 400 Bad Request with the reason as body. *)
  | Upgrade_required
  (** 426 Upgrade Required; the response must carry
          [Sec-WebSocket-Version: 13]. *)

(** Validates an upgrade request per RFC 6455 §4.2.1: requires HTTP/1.1,
    [GET], a non-empty [Host], [Upgrade: websocket] (case-insensitive),
    a [Connection] token list containing [upgrade] (case-insensitive),
    [Sec-WebSocket-Version: 13] (anything else yields [Upgrade_required]),
    and a 24-char Base64 [Sec-WebSocket-Key] decoding to 16 bytes. *)
val validate : Ax_types.Request.t -> validation

(** Builds the [101 Switching Protocols] response: [Upgrade: websocket],
    [Connection: Upgrade], [Sec-WebSocket-Accept: accept], and optionally
    [Sec-WebSocket-Protocol: subprotocol]. Postcondition: status code is
    101 and the accept header is present. *)
val response : ?subprotocol:string -> string -> Ax_types.Response.t

(** Negotiates [Sec-WebSocket-Protocol]: [supported] is the server's
    non-empty list; returns the first client-offered token that is also
    in [supported] ([Ok (Some t)]), [Ok None] when the client offered no
    usable protocol, or [Error _] when the client offered protocols but
    none intersect the server's list. *)
val select_subprotocol
  :  string list
  -> Ax_types.Request.t
  -> (string option, string) result
