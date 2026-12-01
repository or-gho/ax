(** Immutable key-value session payload stored in an HMAC-signed cookie. *)
type t

val empty : t
val get : string -> t -> string option
val set : string -> string -> t -> t
val remove : string -> t -> t
val to_list : t -> (string * string) list

(** Extracts and verifies the signed session cookie (default name
    ["ax_session"]). Returns [empty] if missing, tampered, or malformed. *)
val read : secret:Signed_cookie.secret -> ?cookie_name:string -> Ax.Request.t -> t

(** Convenience helper reading the session from [Ax.Context.request ctx]. *)
val load : secret:Signed_cookie.secret -> ?cookie_name:string -> Ax.Context.t -> t

(** Signs [t] (hex-encoding the length-prefixed frame so arbitrary bytes are
    RFC 6265 cookie-safe) and attaches a [Set-Cookie] header via
    [Ax.Response.with_cookie] (defaults: [cookie_name = "ax_session"],
    [path = "/"], [http_only = true], [same_site = Lax], [secure = false]).
    If [t] is empty, emits a clearing cookie via [Ax.Response.clear_cookie]. *)
val commit
  :  secret:Signed_cookie.secret
  -> ?cookie_name:string
  -> ?path:string
  -> ?max_age:int
  -> ?secure:bool
  -> ?same_site:Ax.Cookie.same_site
  -> t
  -> Ax.Response.t
  -> Ax.Response.t

(** Emits a clearing cookie via [Ax.Response.clear_cookie] (default
    [cookie_name = "ax_session"], [path = "/"]). *)
val clear
  :  ?cookie_name:string
  -> ?path:string
  -> ?domain:string
  -> Ax.Response.t
  -> Ax.Response.t

(** Loads [t] from the incoming request into a per-request [Atomic.t] slot in
    [Ax.Context.t] before calling [next], and commits back onto the response
    ONLY when [update_context] actually modified the session. *)
val middleware
  :  secret:Signed_cookie.secret
  -> ?cookie_name:string
  -> ?path:string
  -> ?max_age:int
  -> ?secure:bool
  -> ?same_site:Ax.Cookie.same_site
  -> unit
  -> Ax.Middleware.t

val from_context : Ax.Context.t -> t
val update_context : (t -> t) -> Ax.Context.t -> unit
