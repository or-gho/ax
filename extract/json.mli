(** The decoder is injected so [extract/] does not depend on a JSON library.
    Malformed JSON text fails with [Malformed_json]; decoder failures are
    reported as [Invalid_format { source = "json" }]. *)
val json : ?max_bytes:int -> (string -> ('a, string) result) -> 'a Extractor.t
