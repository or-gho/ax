val make : ?min_bytes:int -> unit -> Ax.Middleware.t
(** Compresses response bodies at or above [min_bytes] (default 1024) when the
    client accepts the encoding. Bodies smaller than [min_bytes] are passed
    through unchanged. *)
