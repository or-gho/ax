# Agent Operating Rules — `ax` Web Framework

## 1. Architecture & Descent Discipline
- **Single-Level Descent:** Hold only one box level in context at a time. Never implement a child box until its parent `README.md` spec and `.mli` contract are complete.
- **Strict Boundary Rules:**
  1. `http1/` knows nothing about sockets or routing.
  2. `core/` knows nothing about sockets or wire formats.
  3. `io/` knows nothing about routing or middleware.
  4. Only `lib/` (`ax`) wires `io/` and `core/` together.
- **Dependency Direction:** `ax (lib) → io, core`; `io → http1, core`; `core → router, types`; `extract/ → core, types`; `middleware → core`. Never introduce cycles.

## 2. Package & Module Names (post-E6a)
- One opam package `ax` contains namespaced sub-libraries: `ax.types` (`Ax_types`), `ax.router` (`Ax_router`), `ax.http1` (`Ax_http1`), `ax.core` (`Ax_core`), `ax.extract` (`Ax_extract`), `ax.middleware` (`Ax_middleware`), `ax.io` (`Ax_io`), `ax.ws` (`Ax_ws`). Optional plugins: `ax-yojson`, `ax-compress`, `ax-crypto`, `ax-tls`.
- `lib/` is the `ax` facade: `module App = Ax_core.App`, `module Extract = Ax_extract`, etc. User code should `open Ax`; box internals qualify with `Ax_*` names. Never reference the old bare `Core`/`Router`/`Io` names — they collide with Jane Street `Core`.
- `lib/dune` uses `(re_export ax.types) …` so `(libraries ax)` alone suffices downstream. `mdx` stanzas still list the `ax.*` libraries explicitly (the toplevel does not see re-exports).

## 3. Canonical Idioms
- **`t`-last pipes:** `App.create () |> App.use mw |> App.get "/path" handler`; `Response.text "hi" |> Response.with_cookie c |> Session.commit ~secret s resp`.
- **Applicative extractors:** `Extract.handle (let+ (Params.int "id") and+ (Query.int "page") in ...)` or `Extract.run` + `match`; errors render via `Extract.error_response` (400/413).
- **In-memory tests:** `Ax.Test.client app` then `Ax.Test.get/post_form/…` — stateful cookie jar, no sockets.
- **Sessions:** `Ax_crypto.Session.load ~secret ctx` → mutate → `Session.commit ~secret s resp`; or `Session.middleware ~secret ()` with `Session.from_context`/`update_context` (Set-Cookie only when dirty).

## 4. Mandatory Build Order (Top-Down Contracts)
1. **High-Level API First:** Review and finalize the top-level user ergonomics (`lib/`, `core/handler`, `core/context`, `extract/`, `middleware/`).
2. **Paired Contracts Second:** Write `.mli` interfaces and paired `assert` airlocks across every box seam (see `.agents/skills/paired-contracts/SKILL.md`).
3. **Low-Level Implementation Third:** Implement leaf boxes (`types/`, `http1/`, `router/`, `io/`) against the contracts.
4. **Verify Last:** Write `ppx_expect` snapshot tests and `QCheck` property tests for every box (see `.agents/skills/ocaml-testing/SKILL.md`).

## 5. Formatting & Verification Gates
- `dune fmt` must stay clean: `.ocamlformat` is `version = 0.30.0`, `profile = janestreet`. Every `(** ... *)` docstring goes **above** its `type`/`val` with a blank line before it (Warning 50 otherwise).
- Gates before commit: `dune fmt` → `dune build @check` → `dune build @all @runtest` (unit + `ppx_expect` + `QCheck` + `mdx` + examples). `dune runtest` writes `.corrected` files — promote them into place.
- Standard OCaml 5.5 only: no OxCaml syntax (`@@ portable`, `@ local`, `exclave_`, `[@zero_alloc]`, unboxed types) outside the `oxcaml` workspace.

## 6. Referenced Skills
- `.agents/skills/paired-contracts/SKILL.md` — Two-sided contracts across module boundaries.
- `.agents/skills/ocaml-testing/SKILL.md` — `ppx_expect` snapshots and `QCheck` suites in `test/`.
- `.agents/skills/layer-descent/SKILL.md` — Checklist for descending into remaining boxes.
- `.agents/skills/code-audit/SKILL.md` — Anti-bloat audit required before marking work complete.
- `.agents/skills/oxcaml-idioms/SKILL.md` — OxCaml syntax/unboxed-layout rules (oxcaml workspace only).

## 7. Shell Environment (`fish`)
- The host interactive shell is **`fish`**, NOT `bash`/`sh`.
- Prefer `just` recipes (`just check`, `just pkg <dir>`, `just test-only <file>`, `just bench`, `just gate`, `just advance "<msg>"`) for build and test commands.
- When running shell commands directly:
  - Never use `VAR=val cmd` prefix assignment (use `env VAR=val cmd`), `$(...)` (use `(...)`), or POSIX heredocs (`<< 'EOF'`).
  - For complex pipelines, loops, or multi-step scripts, wrap them in `bash -c '...'`.
