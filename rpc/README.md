# `ax-rpc` — Typed Codec-Agnostic RPC for `ax`

**Purpose:** tRPC/Connect-style typed procedures (`query` over `GET`,
`mutation` over `POST`) with pluggable codecs, mounted onto any `Ax.App.t`.
Zero dependencies beyond `ax` — serialization is whatever `'a codec` you
supply (`Ax_yojson`, `Marshal`, s-expressions, or custom formats).

**Owns:**
- `Ax_rpc.codec` — `{ encode : 'a -> string; decode : string -> ('a, string) result }`
- Built-in codecs: `unit`, `string`, `int`, `bool`
- `Ax_rpc.query` / `Ax_rpc.mutation` — typed procedure constructors
- `Ax_rpc.router` — immutable procedure registry (`empty`, `add`, `proc`)
- `Ax_rpc.mount` — HTTP dispatch under a prefix (default `/rpc`)
- `Ax_rpc.call` — in-process typed invocation (no HTTP round-trip)
- `Ax_rpc.error` + `status_of_error` — structured errors → HTTP statuses

**Does not do:** routing, middleware composition, socket handling, or any
specific wire format.

```ocaml
open Ax
open Ax_rpc

let router =
  empty
  |> add
       (query "greet" ~input:string ~output:string
          (fun _ctx name -> Ok ("hi " ^ name)))
  |> add
       (mutation "add" ~input:int ~output:int
          (fun _ctx n -> Ok (n + 1)))

let app = mount router (App.create ())

(* GET  /rpc/greet?input=world  -> 200 "hi world"
   POST /rpc/add                 -> 200 "42"   (body: 41)
   GET  /rpc/nope                 -> 404 {"error":{"code":"not_found",...}}
   POST /rpc/greet                -> 405 Allow: GET *)
```

Queries read `?input=<encoded>` (absent ⇒ `""`, so `unit` queries need no
query string). Mutations read the request body, capped by `~max_body_bytes`
(default 1 MiB; oversized ⇒ 413). Decode failures ⇒ 400. Error bodies are
JSON `{"error":{"code":...,"message":...}}` with proper string escaping —
override with `~encode_error` or `~content_type` for other wire formats.

`call` invokes a procedure in-process with typed input/output (no
serialization); it raises `Invalid_argument` if the procedure was never
registered on the router.
