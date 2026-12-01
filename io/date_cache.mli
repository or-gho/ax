(** Formats [epoch] seconds since the Unix epoch as an RFC 7231
    IMF-fixdate, e.g. ["Wed, 02 Dec 2026 00:41:00 GMT"], with zero-padded
    day/hour/minute/second fields. Pure and deterministic. *)
val format_gmt : int -> string

(** The cached HTTP [Date:] header line plus its terminating blank line
    (["Date: <IMF-fixdate>\r\n\r\n"]), refreshed at most once per second.
    Cache hits allocate nothing: the stored immutable string is returned
    directly. Suitable for zero-copy [writev] splicing into a response
    head that already ends with ["\\r\\n"]. *)
val current_header_suffix : unit -> string
