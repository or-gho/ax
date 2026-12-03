(** Typed, codec-agnostic RPC procedures mounted onto [Ax.App.t].

    Define procedures with {!query} (HTTP [GET], input passed via [?input=...]
    query parameter) and {!mutation} (HTTP [POST], input passed via request
    body), group them into a {!router}, and mount via {!mount}. *)

(** {1 Codecs} *)

(** Bidirectional wire codec for RPC inputs and outputs. *)
type 'a codec =
  { encode : 'a -> string
  ; decode : string -> ('a, string) result
  }

(** Unit codec encoding [""] and accepting [""] or ["null"]. *)
val unit : unit codec

(** Identity string codec. *)
val string : string codec

(** Base-10 integer codec. *)
val int : int codec

(** Boolean codec (["true"] / ["false"]). *)
val bool : bool codec

(** {1 Errors} *)

(** Structured RPC application or protocol error. *)
type error =
  { code : [ `Bad_request | `Unauthorized | `Forbidden | `Not_found | `Internal ]
  ; message : string
  }

(** Map an RPC {!error} to its corresponding HTTP status. *)
val status_of_error : error -> Ax.Status.t

(** {1 Procedures & Router} *)

(** Opaque typed procedure definition. *)
type ('req, 'res) proc

(** Define a read-only query procedure dispatched over HTTP [GET].
    @raise Invalid_argument if [name] is empty or contains ['/'] or whitespace. *)
val query
  :  string
  -> input:'req codec
  -> output:'res codec
  -> (Ax.Context.t -> 'req -> ('res, error) result)
  -> ('req, 'res) proc

(** Define a side-effecting mutation procedure dispatched over HTTP [POST].
    @raise Invalid_argument if [name] is empty or contains ['/'] or whitespace. *)
val mutation
  :  string
  -> input:'req codec
  -> output:'res codec
  -> (Ax.Context.t -> 'req -> ('res, error) result)
  -> ('req, 'res) proc

(** Procedure name. *)
val proc_name : ('req, 'res) proc -> string

(** Immutable collection of registered RPC procedures. *)
type router

(** Empty RPC router. *)
val empty : router

(** Register a procedure on [router].
    @raise Invalid_argument if a procedure with the same name is already registered. *)
val add : ('req, 'res) proc -> router -> router

(** Pipe-friendly alias for {!add} ([router |> proc p]). *)
val proc : ('req, 'res) proc -> router -> router

(** {1 Mounting & Invocation} *)

(** Mount all procedures in [router] onto [app] under [prefix] (e.g. ["/rpc"]).
    Each procedure [p] is exposed at [<prefix>/<proc_name p>].
    - [query] expects [GET] with optional [?input=<encoded>] (defaults to [""]
      when omitted so {!unit} queries need no query string).
    - [mutation] expects [POST] with request body up to [?max_body_bytes]
      (default [1_048_576]).
    - Decode failures return [400 Bad Request]; unknown procedures under
      [prefix] return [404 Not Found]; wrong HTTP methods return.
    @param content_type Response [Content-Type] header value (default
      ["application/json; charset=utf-8"]).
    @param encode_error Custom error formatter (default formats a clean JSON
      object [{"error":{"code":...,"message":...}}] with proper JSON string
      escaping). *)
val mount
  :  ?prefix:string
  -> ?max_body_bytes:int
  -> ?content_type:string
  -> ?encode_error:(error -> string)
  -> router
  -> Ax.App.t
  -> Ax.App.t

(** In-process typed invocation against a [router] without HTTP serialization
    overhead (useful for unit tests and server-side calls). *)
val call
  :  router
  -> ?ctx:Ax.Context.t
  -> ('req, 'res) proc
  -> 'req
  -> ('res, error) result
