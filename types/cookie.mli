
@@ portable

type same_site = Strict | Lax | None_

type t : value mod portable
(** A validated [Set-Cookie] value: name/value pair plus optional attributes.
    Construction rejects header-injection characters so [to_set_cookie_header]
    is always safe to emit as a single header line. *)

val make :
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:same_site ->
  string ->
  string ->
  (t, string) result
(** [make ?path ?domain ?max_age ?secure ?http_only ?same_site name value]
    validates [name] (RFC 6265 token: non-empty visible ASCII excluding CTLs
    and separators) and [value] / attribute strings (no CTLs, CR/LF, or [';']
    header-injection characters). All optional attributes are left unset
    unless passed. [SameSite=None_] requires [secure=true] per modern
    RFC 6265bis rules and returns [Error _] otherwise. *)

val make_exn :
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:same_site ->
  string ->
  string ->
  t
(** Like [make], raising [Invalid_argument] on invalid cookie attributes. *)

val session :
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?secure:bool ->
  ?same_site:same_site ->
  string ->
  string ->
  t
(** Safe-by-default browser cookie builder (raises [Invalid_argument] on bad
    input): defaults to [path = "/"], [http_only = true], [same_site = Lax],
    [secure = false]. *)

val clearing : ?path:string -> ?domain:string -> string -> t
(** Produces an immediate expiration cookie ([value = ""], [max_age = 0],
    [path] defaulting to ["/"]). Raises [Invalid_argument] if [name] is
    invalid. *)

val name : t -> string
val value : t -> string

val to_set_cookie_header : t -> string
(** Serializes to a single [Set-Cookie] header value. Postcondition: the
    result is non-empty and contains no ['\r'], ['\n'], or ['\x00'] bytes.
    Paired airlock: callee asserts the wire-safety invariant; caller
    ([Response.with_cookie]) asserts a [set-cookie] header was appended. *)

(** Constructor-style debug rendering for snapshot tests. *)
val to_debug_string : t -> string

val pp : Format.formatter -> t -> unit
