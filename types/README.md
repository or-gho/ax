# `types/` Box

**Purpose:** Defines the data types that cross box boundaries so no other box redefines them.

**Owns:**
Method, Status, Version, Headers, Request (head and body), Response (head and body), Body, Error.

**Does not do:**
Parsing, serialization, I/O, routing, or running user code. No handler or context types (those live in `core`).

**Types (what each represents, not code yet):**
- **Method**: the standard HTTP methods; extensible for unknown ones.
- **Status**: a status code with its reason phrase.
- **Version**: HTTP/1.0 or HTTP/1.1.
- **Headers**: ordered, case-insensitive names, possibly repeated values.
- **Body**: how bytes reach or leave a handler (fully buffered, or streamed in chunks).
- **Request**: method, target (path and query), version, headers, body.
- **Response**: status, headers, body.
- **Error**: the failures that can cross a boundary (malformed request, timeout, body too large).

**Depends on:** Nothing (stdlib only)

**Depended on by:** `io/`, `http1/`, `core/`, `router/`, `middleware/`, `extract/`

**Invariants:**
- Header names compare case-insensitively.
- A Request always has a method and a target.
- A Response always has a status.
- A Body is consumed at most once.

**Children:**
- `method/` - HTTP method representation
- `status/` - HTTP status codes and reason phrases
- `version/` - HTTP version (1.0 or 1.1)
- `headers/` - Header collection with case-insensitive lookup
- `body/` - Request/response body representation
- `request/` - Request type (method, target, version, headers, body)
- `response/` - Response type (status, headers, body)
- `error/` - Error types that cross boundaries

## Example

```ocaml
open Ax_types

let () =
  assert (Method.to_string Method.Get = "GET");
  assert (Status.to_int Status.ok = 200);
  let headers =
    match Headers.of_list [("content-type", "application/json")] with
    | Ok h -> h
    | Error e -> failwith e
  in
  assert (Headers.get headers "Content-Type" = Some "application/json");
  let target = Request.Target.make "/users" ~query:"id=1" in
  let req = Request.make Method.Get target Version.Http11 headers Body.empty in
  assert (Request.method_ req = Method.Get);
  let resp = Response.make Status.ok headers Body.empty in
  assert (Status.to_int (Response.status resp) = 200);
  (* Ergonomic builders for handler responses *)
  let j = Response.json ~status:Status.created "{\"id\":1}" in
  assert (Status.to_int (Response.status j) = 201);
  assert (Headers.get (Response.headers j) "content-type"
          = Some "application/json; charset=utf-8");
  let r =
    Response.text "missing id"
    |> Response.with_header "x-request-id" "abc-123"
  in
  assert (Headers.get (Response.headers r) "x-request-id" = Some "abc-123");
  let redir = Response.redirect "/login" in
  assert (Status.to_int (Response.status redir) = 302);
  assert (Headers.get (Response.headers redir) "location" = Some "/login");
  let cookie = Cookie.session ~max_age:3600 "sid" "tok_123" in
  let resp = Response.redirect "/dashboard" |> Response.with_cookie cookie in
  assert (List.length (Headers.get_all (Response.headers resp) "set-cookie") = 1);
  assert (Cookie.name cookie = "sid" && Cookie.value cookie = "tok_123");
  assert
    (match Cookie.make ~same_site:Cookie.None_ "n" "v" with
     | Error _ -> true
     | Ok _ -> false)
```

Streaming bodies and Server-Sent Events:

```ocaml
open Ax_types

let () =
  (* Pull-stream body: Some chunk emits, Some "" yields, None ends. *)
  let chunks = Queue.create () in
  List.iter (fun s -> Queue.add s chunks) [ "a"; "b"; "c" ];
  let resp =
    Response.stream ~content_type:"text/plain" (fun () ->
        if Queue.is_empty chunks then None else Some (Queue.pop chunks))
  in
  assert (Body.is_stream (Response.body resp));
  (match Body.take_stream (Response.body resp) with
   | Ok pull ->
     assert (pull () = Ok (Some "a") && pull () = Ok (Some "b"))
   | Error _ -> failwith "stream not takeable");
  (* SSE: typed events formatted into a text/event-stream response. *)
  let sse =
    Response.sse
      (List.to_seq
         [ Sse.event ~event:"tick" ~id:"1" "hello";
           Sse.event "line1\nline2" ])
  in
  assert
    (Headers.get (Response.headers sse) "content-type"
     = Some "text/event-stream; charset=utf-8");
  assert
    (Headers.get (Response.headers sse) "x-accel-buffering" = Some "no");
  assert (Body.is_stream (Response.body sse));
  assert
    (Sse.format (Sse.event "a\nb") = "data: a\ndata: b\n\n")
```

For the receiving side, `Sse.Parser` incrementally decodes
`text/event-stream` bytes into `Sse.event` values following the WHATWG
grammar (multi-line `data:`, comments, `event:`/`id:`/`retry:`, `\r\n` /
`\n` / lone `\r` endings) across arbitrary chunk boundaries:

```ocaml
let p = Sse.Parser.create () in
let evs =
  Sse.Parser.feed p "event: tick\ndata: hello\n\n" @ Sse.Parser.flush p
in
assert (List.length evs = 1)
```

Pull-based request bodies let a handler consume a large upload
chunk-by-chunk instead of buffering it whole. `Body.of_stream` wraps a
`unit -> (string option, string) result` puller; `read_chunk`,
`iter_chunks`, and `drain_to_string` consume it, while `Body.take`,
`Body.contents`, and `Body.length` keep working on fixed bodies (streams
drain through `Body.to_string` for legacy callers):

```ocaml
open Ax_types

let () =
  let chunks = Queue.create () in
  List.iter (fun s -> Queue.add s chunks) [ "he"; "llo" ];
  let body =
    Body.of_stream
      ~content_length:5
      (fun () ->
         if Queue.is_empty chunks
         then Ok None
         else Ok (Some (Queue.pop chunks)))
  in
  assert (Body.is_stream body);
  assert (Body.length body = 5);
  (match Body.drain_to_string ~max_bytes:16 body with
   | Ok s -> assert (s = "hello")
   | Error _ -> failwith "drain failed");
  (* Repeated EOF is stable: further pulls keep returning [Ok None]. *)
  assert (Body.read_chunk body = Ok None)
```

**Open questions:**
1. **Buffered body only in Phase 1, or streaming from the start?**
   - Decision: Start with fully buffered bodies for Phase 1, but design the Body type to support streaming as an extension.
   - Rationale: Easier to implement initially, can optimize later without breaking the API.

2. **Are header names stored as strings or as a known-header variant plus a fallback?**
   - Decision: Use a known-header ADT for common headers plus a string fallback for unknown headers.
   - Rationale: Enables efficient handling of common headers while remaining extensible.

3. **Which of these types need OxCaml modes or unboxed layouts?**
   - Decision: Defer to child level specs where concrete types are designed.
   - Rationale: Performance constraints should be addressed when designing actual implementations, not at the boundary type level.
