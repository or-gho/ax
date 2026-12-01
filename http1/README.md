# `http1/` Box

**Purpose:** Pure parsing and serialization of HTTP/1.1 requests and responses.

**Owns:**
- HTTP/1.1 request line parsing
- Header parsing and serialization
- Chunked transfer encoding handling
- Content-Length body handling
- Response serialization

**Does not do:**
- Any I/O operations
- Routing decisions
- User logic execution
- Middleware execution
- Business logic

**Inputs:** Raw byte chunks supplied by `io/`

**Outputs:** Parsed request components and `types/error/` failures to `io/`; serialized response bytes to `io/`

**Depends on:**
- `types/` (for `Request`, `Response`, `Headers`, `Method`, `Status`)

**Depended on by:**
- `io/` (calls http1 for parsing/serialization)
- `core/` (receives parsed requests)

**Invariants:**
- Must correctly parse all valid HTTP/1.1 requests
- Must correctly serialize all valid responses
- Must handle chunked encoding and Content-Length correctly
- Must be stateless and deterministic

**Children:**
- `request_parser/` - Incremental request-line and request-head parsing
- `header_parser/` - Header field parsing and validation
- `body_reader/` - Content-Length and chunked request body reading
- `response_serializer/` - Response-to-bytes serialization
- `limits/` - Parsing limits and body-limit detection

**Decisions:**
- Parsing is incremental: parsers return either a completed result, a `Need_more_bytes` state, or a typed `types/error/` failure. `io/` owns supplying further bytes; `http1/` owns parser state and classification.
- Body-limit detection lives in `limits/` and reports the approved `types/error/` body-limit failure: always the configured limit, plus declared size only when present; never an inferred total. `core/error_handling/` maps this error to 413.

**Open questions:**
- Should we support HTTP/2 in the future?
- What's the minimal set of required headers?
- What exact request-target forms and obsolete header forms are accepted in Phase 1?
- What default and configurable limits apply to request-line, header-count, header-byte, and body sizes?
- How are conflicting or invalid Content-Length and Transfer-Encoding fields classified?
- What buffering strategy bounds memory for the Phase 1 buffered body?
- Which response body framing is selected when Content-Length is absent, and which statuses suppress bodies?

## Example

```ocaml
open Ax_http1
open Ax_types

let () =
  (* Parse a complete request in one feed. *)
  let wire = "GET /users/42?id=1 HTTP/1.1\r\nHost: example.com\r\n\r\n" in
  let buf = Bytes.of_string wire in
  let parser = Request_parser.create () in
  (match Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf) with
   | (Request_parser.Request (req, _), _) ->
     assert (Method.to_string (Request.method_ req) = "GET");
     assert (Request.Target.path (Request.target req) = "/users/42")
   | _ -> failwith "expected a complete request");

  (* Read a chunked body. *)
  let body = Body_reader.create ~framing:Body_reader.Chunked () in
  let chunked = "4\r\nWiki\r\n5\r\npedia\r\n0\r\nX-T: v\r\n\r\n" in
  let cbuf = Bytes.of_string chunked in
  (match Body_reader.feed body ~buf:cbuf ~off:0 ~len:(Bytes.length cbuf) with
   | (Body_reader.Body (b, _), _) -> assert (Body.take b = Some "Wikipedia")
   | _ -> failwith "expected a complete body");

  (* Serialize a response. *)
  let resp = Response.make Status.ok Headers.empty (Body.of_string "hi") in
  (match Response_serializer.serialize resp with
   | Ok bytes ->
     assert (Bytes.length bytes > 0);
     Printf.printf "serialized %d bytes\n%!" (Bytes.length bytes)
   | Error _ -> failwith "serialization failed");

  (* Chunked streaming: headers pick the framing mode, chunks are framed
     incrementally by the caller (io/connection). *)
  let contains s sub =
    let n = String.length sub and m = String.length s in
    let rec go i =
      i + n <= m
      && (String.sub s i n = sub || go (i + 1))
    in
    go 0
  in
  let stream_resp =
    Response.stream ~content_type:"text/event-stream"
      (fun () -> Some "data: hi\n\n")
  in
  let (head, mode) = Response_serializer.serialize_stream_headers stream_resp in
  (match mode with
   | `Chunked -> assert (contains head "transfer-encoding: chunked")
   | `Close_delimited -> ());
  assert (not (contains head "content-length"));
  assert (Response_serializer.encode_chunk "" = "");
  assert (Response_serializer.encode_chunk "ab" = "2\r\nab\r\n");
  assert (Response_serializer.final_chunk = "0\r\n\r\n")
```
