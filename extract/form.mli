val string : ?max_bytes:int -> string -> string Extractor.t
val string_opt : ?max_bytes:int -> string -> string option Extractor.t
val int : ?max_bytes:int -> string -> int Extractor.t

(** Fields are parsed from an [application/x-www-form-urlencoded] request
    body (bounded to 1 MiB, or [?max_bytes] when given). The buffered body is
    read idempotently, so several field extractors can share one request.
    '+' decodes to a space and %XX percent-escapes are decoded in both names
    and values; malformed escapes fail with [Invalid_format { source = "form" }].
    Requests without a matching [Content-Type] fail before the body is read. *)
val int_opt : ?max_bytes:int -> string -> int option Extractor.t
