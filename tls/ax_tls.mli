val server_config : cert:string -> key:string -> (Tls.Config.server, string) result
(** [server_config cert key] decodes a PEM certificate chain and PEM private
    key, then builds a [Tls.Config.server] with them as the sole certificate
    chain. [Error msg] describes the first PEM/config failure. *)

val serve : Tls.Config.server -> Ax.App.t -> Unix.file_descr -> unit
(** [serve config app fd] performs a TLS handshake on [fd] and then runs the
    HTTP/1.1 connection loop ([Ax.Io.Connection]) over the TLS stream: reads
    via [Tls_unix.read], dispatches each request through [app], and writes
    responses via [Tls_unix.write]. Returns when the peer closes or an error
    occurs; [fd] is closed by [Tls_unix.close]. No read/write timeouts are
    applied in this phase. *)
