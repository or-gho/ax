# `ax-yojson` (Optional JSON Helpers)

**Purpose:** Optional JSON conveniences for `ax`, isolated so core `ax` stays
free of third-party runtime dependencies.

**Owns:**
- `Ax_yojson.body` — an `Extract`-compatible body extractor that parses the
  request body with `Yojson.Safe.from_string` and runs a user decoder.
- `Ax_yojson.json` — builds an `application/json` response from a
  `Yojson.Safe.t`.

**Depends on:** `ax`, `yojson`. `Yojson.Safe.t` never appears in core `ax`.

**Usage:**

```ocaml
open Ax

let app =
  App.create ()
  |> fun a ->
  App.post a "/greet" (fun ctx ->
      match Extract.run
          (Ax_yojson.body (function
             | `Assoc [ ("name", `String name) ] -> Ok name
             | _ -> Error "expected {\"name\": string}"))
          ctx with
      | Ok name -> Ax_yojson.json (`Assoc [ ("greeting", `String ("hi " ^ name)) ])
      | Error _ -> Response.text ~status:Status.bad_request "bad json")
```
