(** Typed, codec-agnostic RPC procedures mounted onto [Ax_core.App.t].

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
val status_of_error : error -> Ax_types.Status.t

(** {1 Procedures & Router} *)

(** Opaque typed procedure definition. *)
type ('req, 'res) proc

(** Define a read-only query procedure dispatched over HTTP [GET].
    @raise Invalid_argument if [name] is empty or contains ['/'] or whitespace. *)
val query
  :  string
  -> input:'req codec
  -> output:'res codec
  -> (Ax_core.Context.t -> 'req -> ('res, error) result)
  -> ('req, 'res) proc

(** Define a side-effecting mutation procedure dispatched over HTTP [POST].
    @raise Invalid_argument if [name] is empty or contains ['/'] or whitespace. *)
val mutation
  :  string
  -> input:'req codec
  -> output:'res codec
  -> (Ax_core.Context.t -> 'req -> ('res, error) result)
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

(** {1 Procedure Introspection & Codec Helpers} *)

(** Transport kind of an RPC procedure. *)
type kind =
  [ `Query
  | `Mutation
  ]

(** Transport kind of [proc]. *)
val proc_kind : ('req, 'res) proc -> kind

(** Input codec of [proc]. *)
val input_codec : ('req, 'res) proc -> 'req codec

(** Output codec of [proc]. *)
val output_codec : ('req, 'res) proc -> 'res codec

(** Build a {!codec} from user-supplied JSON serializer/deserializer functions
    (e.g. [Yojson.Safe.to_string] / [Yojson.Safe.from_string]), keeping [ax-rpc]
    free of third-party JSON dependencies. *)
val make_codec
  :  encode:('a -> string)
  -> decode:(string -> ('a, string) result)
  -> 'a codec

(** {1 Isomorphic Wire Client} *)

(** Transport-agnostic wire helpers for calling mounted {!proc} endpoints from
    any HTTP client ([fetch], [Ax.Test], native HTTP clients) using the exact
    same [('req, 'res) proc] definition shared with the server. *)
module Client : sig
  (** Transport-independent HTTP request descriptor. *)
  type wire_request =
    { meth : [ `GET | `POST ]
    ; path : string
    ; query : (string * string) list
    ; headers : (string * string) list
    ; body : string
    }

  (** Format {!wire_request.path} and {!wire_request.query} into a request
      target URI (e.g. ["/rpc/add?input=42"]), percent-encoding query keys and
      values per RFC 3986. *)
  val request_uri : wire_request -> string

  (** Encode a typed procedure call into a {!wire_request} matching {!mount}.
      @param prefix Mount prefix (default ["/rpc"]).
      @param content_type Request [Content-Type] for mutations (default
        ["application/json; charset=utf-8"]). *)
  val encode_request
    :  ?prefix:string
    -> ?content_type:string
    -> ('req, 'res) proc
    -> 'req
    -> wire_request

  (** Decode an HTTP response ([status] + [body]) for [proc] back into a typed
      result.
      - On [200], decodes [body] via [output_codec proc] (mapping decode errors
        to [Error { code = `Internal; ... }]).
      - On non-[200], parses the structured JSON error object emitted by
        {!mount}'s default error encoder, falling back to mapping [status]
        ([400]/[401]/[403]/[404]/[500]) with the raw [body] as [message]. *)
  val decode_response
    :  ('req, 'res) proc
    -> status:int
    -> body:string
    -> ('res, error) result
end

(** {1 Mounting & Invocation} *)

(** Mount all procedures in [router] onto [app] under [prefix] (e.g. ["/rpc"]).
    Each procedure [p] is exposed at [<prefix>/<proc_name p>].
    - [query] expects [GET] with optional [?input=<encoded>] (defaults to [""]
      when omitted so {!unit} queries need no query string).
    - [mutation] expects [POST] with request body up to [?max_body_bytes]
      (default [1_048_576]).
    - Decode failures return [400 Bad Request]; unknown procedures under
      [prefix] (including nested paths and the bare prefix) return
      [404 Not Found] with a JSON error body; wrong HTTP methods return
      [405] with an [Allow] header.
    Procedures dispatch through real wildcard router entries, so
    [App.use] middleware runs before every RPC handler and
    [App.merge]/[App.scope] preserve the routes (unlike [App.not_found],
    which bypasses route middleware composition).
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
  -> Ax_core.App.t
  -> Ax_core.App.t

(** In-process typed invocation against a [router] without HTTP serialization
    overhead (useful for unit tests and server-side calls). *)
val call
  :  router
  -> ?ctx:Ax_core.Context.t
  -> ('req, 'res) proc
  -> 'req
  -> ('res, error) result
