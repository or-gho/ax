(** [body ?max_bytes decode] reads the raw request body (bounded by
    [max_bytes], defaulting to the extract body limit), parses it with
    [Yojson.Safe.from_string], and runs [decode] on the resulting JSON value.
    Malformed JSON yields [Extractor.Malformed_json]; a [decode] failure
yields [Extractor.Invalid_format { source = "json" }]. *)
val body : ?max_bytes:int -> (Yojson.Safe.t -> ('a, string) result) -> 'a Ax.Extract.t

(** [json ?status ?headers value] serializes [value] with
    [Yojson.Safe.to_string] and returns it via [Ax.Types.Response.json]
    ([application/json; charset=utf-8] unless a Content-Type is supplied). *)
val json
  :  ?status:Ax.Types.Status.t
  -> ?headers:Ax.Types.Headers.t
  -> Yojson.Safe.t
  -> Ax.Types.Response.t
