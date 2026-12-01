# `extract/` Box

**Purpose:** Provides typed access to request data (params, query, headers, cookies, JSON body).

**Owns:**
- Typed parameter extraction from `Ax_core.Context.t` / `Types.Request.t`
- Query string parsing
- Header lookup
- Cookie parsing
- JSON body decoding through an injected decoder
- Extractor composition helpers

**Does not do:**
- Routing decisions
- Writing responses or constructing `Types.Response.t`
- Mutating global state
- Business logic execution

**Inputs:** `Ax_core.Context.t` containing the `Types.Request.t`, route parameters, and typed state

**Outputs:** `('a, Extract_error.t) result`; never an HTTP response

**Depends on:**
- `core/` (for `Context.t`)
- `types/` (for `Request`, `Headers`, `Body`, and shared error payloads)

**Depended on by:**
- `lib/` (`ax`) (public re-export)
- User handlers through the public `Extract` API

**Invariants:**
- Extraction must be type-safe
- Errors must be descriptive and actionable
- No panics during extraction
- Must handle missing data gracefully
- Extractors return `result`; they do not short-circuit the server or write responses

**Children:**
- `params/` - Path parameter extraction
- `query/` - Query string extraction
- `headers/` - Header extraction
- `cookies/` - Cookie extraction
- `json/` - JSON body extraction with an injected decoder
- `combinators.ml` - Extractor composition (`let*`, `let+`, `and+`), re-exported at the `Extract` top level

```ocaml
open Ax_extract
open Ax_core
open Ax_types

let headers l =
  match Headers.of_list l with Ok h -> h | Error e -> failwith e

let params l =
  match Ax_router.Params.of_list l with Ok p -> p | Error e -> failwith e

let () =
  let req =
    Request.make
      Method.Get
      (Request.Target.make "/users/42" ~query:"page=2&name=alice")
      Version.Http11
      (headers [ ("cookie", "session=abc123") ])
      Body.empty
  in
  let ctx = Context.create req (params [ ("id", "42") ]) in
  (match Params.int "id" ctx with
   | Ok n -> Printf.printf "id=%d\n" n
   | Error _ -> print_endline "id: missing");
  (match Query.int "page" ctx with
   | Ok n -> Printf.printf "page=%d\n" n
   | Error _ -> print_endline "page: missing");
  (match Cookies.string "session" ctx with
   | Ok v -> Printf.printf "session=%s\n" v
   | Error _ -> print_endline "session: missing");
  let open Ax_extract in
  let combined =
    (let*) (Params.int "id") (fun id ->
        (let+) (Query.int "page") (fun page -> id * 100 + page))
  in
  (match combined ctx with
   | Ok n -> Printf.printf "combined=%d\n" n
   | Error _ -> print_endline "combined: error")
```

`Ax_extract.Form` reads `application/x-www-form-urlencoded` bodies; several field
extractors can be composed on one request because the body is parsed once:

```ocaml
open Ax_extract
open Ax_core
open Ax_types

let () =
  let body = Body.of_string "email=a%40b.com&remember=on" in
  let req =
    Request.make Method.Post (Request.Target.make "/login" ~query:"")
      Version.Http11
      (Headers.of_list_exn
         [ ("content-type", "application/x-www-form-urlencoded") ])
      body
  in
  let ctx = Context.create req Ax_router.Params.empty in
  let login =
    let open Ax_extract in
    (let*) (Form.string "email") (fun email ->
        (let+) (Form.string_opt "remember") (fun remember ->
            (email, remember)))
  in
  (match login ctx with
   | Ok (email, remember) ->
     Printf.printf "login %s remember=%s\n" email
       (match remember with Some r -> r | None -> "-")
   | Error _ -> print_endline "login: error")
```

**Decisions:**
- Extractors are ordinary functions from `Ax_core.Context.t` to `('a, error) result`; they run when the handler asks for them.
- Required fields fail with `Missing_field`; malformed values fail with `Invalid_format`; oversized bodies fail with `Body_too_large`; malformed JSON fails with `Malformed_json`.
- JSON decoding is injected as `(string -> ('a, string) result)` so `extract/` does not depend on a specific JSON library.
- Path parameters come from `Ax_core.Context.t`; `extract/` never performs route matching.

**Open questions:**
- None for Phase 1; form, multipart, and streaming body extractors can be added later without changing the result contract.
