# `ax-tls` (Optional TLS Termination)

**Purpose:** Optional TLS termination for `ax`, isolated so core `ax` never
imports `tls`, `tls.unix`, `x509`, or `mirage-crypto-rng`.

**Owns:**
- `Ax_tls.server_config` — decodes PEM certificate chain + private key and
  builds a `Tls.Config.server` (`Error msg` on invalid PEM).
- `Ax_tls.serve` — TLS handshake (`Tls_unix.server_of_fd`) then the standard
  `Ax.Io.Connection` HTTP/1.1 loop over `Tls_unix.read`/`write` for one
  accepted `Unix.file_descr`.

**Depends on:** `ax`, `tls`, `tls.unix`, `x509`, `unix`.

**Usage:**

```ocaml
open Ax

let cert_pem = "-----BEGIN CERTIFICATE-----\n...\n-----END CERTIFICATE-----\n"
let key_pem = "-----BEGIN PRIVATE KEY-----\n...\n-----END PRIVATE KEY-----\n"

let () =
  match Ax_tls.server_config ~cert:cert_pem ~key:key_pem with
  | Error msg -> Printf.eprintf "bad tls config: %s\n" msg
  | Ok _config ->
    (* [Ax_tls.serve config app fd] then runs the HTTP/1.1 loop over TLS
       for each accepted [Unix.file_descr] — see ax_tls.mli. *)
    ()
```
