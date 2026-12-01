(** A single uploaded file part from a [multipart/form-data] body. *)
type file =
  { field_name : string
  ; filename : string
  ; content_type : string
    (** Part [Content-Type] header, or ["application/octet-stream"] when the
      part omits it. *)
  ; data : string
  }

(** Parsed multipart body: text fields and file parts, each preserving
    document order. *)
type t =
  { fields : (string * string) list
  ; files : file list
  }

(** Bounds applied while parsing; every limit is checked before the
    corresponding bytes are retained. *)
type limits =
  { max_parts : int
  ; max_field_bytes : int
  ; max_file_bytes : int
  ; max_total_bytes : int
  }

(** Production defaults: 64 parts, 64 KiB per text field, 8 MiB per file,
    10 MiB total body (aligned with [Ax_io.Server.default_config]'s
    [max_body_bytes]). *)
val default_limits : limits

(** Finds a [name=value] or [name="value"] parameter inside a header value
    (e.g. [boundary] in [Content-Type] or [name]/[filename] in
    [Content-Disposition]); returns the value or [None]. *)
val header_param : name:string -> value:string -> string option

(** Looks up a text field by name; later duplicates win is NOT assumed —
    returns the first occurrence. *)
val field : string -> t -> string option

(** Looks up the first file part with the given field name. *)
val file : string -> t -> file option

(** Pure RFC 7578 parser: [parse limits boundary body] splits [body] on the
    [--boundary] delimiter. Malformed structure fails with
    [Extractor.Invalid_format { source = "multipart" }]; exceeded byte/part
    bounds fail with [Extractor.Body_too_large] or [Invalid_format]. *)
val parse : limits -> boundary:string -> body:string -> (t, Extractor.error) result

(** Extracts a [multipart/form-data] request body using [default_limits].
    Requests with a non-multipart [Content-Type] fail with
    [Invalid_format { source = "multipart" }] before the body is read; a
    missing [boundary] parameter fails the same way. *)
val multipart : t Extractor.t

(** Like [multipart] but applies explicit [limits]. *)
val multipart_limited : limits -> t Extractor.t
