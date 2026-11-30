type secret
(** Opaque HMAC-SHA256 key material (>= 32 bytes enforced by
    [secret_of_string]). *)

val secret_of_string : string -> secret
(** [secret_of_string s] wraps [s] as a signing secret.
    Raises [Invalid_argument] if [String.length s < 32]. *)

val sign : secret -> string -> string
(** [sign secret value] returns [value ^ "." ^ hex_hmac_sha256]. *)

val verify : secret -> string -> string option
(** [verify secret signed] returns [Some value] iff [signed] was produced by
    [sign secret] for some value; [None] on tampering or a missing '.'.
    Comparison is constant-time ([Digestif.SHA256.equal]). *)

val extract : secret:secret -> string -> string Ax.Extract.t
(** [extract ~secret name] reads cookie [name] via
    [Ax.Extract.Cookies.string] and verifies its signature.
    [Extractor.Invalid_format] on a tampered signature. *)
