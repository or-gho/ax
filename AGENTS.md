# Agent Operating Rules — `ax` Web Framework

## 1. Architecture, Ownership & Descent Discipline
- **Instruction Ownership:**
  - `AGENTS.md` owns project-wide architecture, dependency direction, package naming, idioms, verification, `fish` shell rules, and `jj` workflow.
  - `.agents/skills/*/SKILL.md` owns detailed procedures for specific tasks (`AGENTS.md` references them rather than duplicating them).
  - Box `README.md` and `.mli` files own local contracts and module boundaries.
  - If instructions ever conflict, surface and resolve the conflict before making architectural changes.
- **Descent & Cross-Box Review:** Cross-box public `.mli` contracts may be designed and reviewed together early (and validated against lower-level capabilities), while implementation descent proceeds one box at a time against a stable parent contract (`README.md`, `.mli`, or both).
- **Strict Boundary Rules:**
  1. `http1/` knows nothing about sockets or routing.
  2. `core/` knows nothing about sockets or wire formats.
  3. `io/` knows nothing about routing or middleware; it accepts `Ax_core.App.t` (which exposes `App.handle : App.t -> Request.t -> Response.t`) and drives socket transport.
  4. `lib/` (`ax`) is the public integration facade wiring and re-exporting all sub-libraries.
- **Dependency Direction:** `ax (lib) → io, core, ws, ...`; `io → http1, core, types`; `core → router, types`; `extract/ → core, types`; `middleware → core`; `ws → types`. Never introduce cycles.

## 2. Package & Module Names (post-E6a)
- One opam package `ax` contains namespaced sub-libraries: `ax.types` (`Ax_types`), `ax.router` (`Ax_router`), `ax.http1` (`Ax_http1`), `ax.core` (`Ax_core`), `ax.extract` (`Ax_extract`), `ax.middleware` (`Ax_middleware`), `ax.io` (`Ax_io`), `ax.ws` (`Ax_ws`). Optional plugins: `ax-yojson`, `ax-compress`, `ax-crypto`, `ax-tls`.
- `lib/` is the `ax` facade: `module App = Ax_core.App`, `module Extract = Ax_extract`, etc. User code should `open Ax`; box internals qualify with `Ax_*` names. Never reference the old bare `Core`/`Router`/`Io` names — they collide with Jane Street `Core`.
- `lib/dune` uses `(re_export ax.types) …` so `(libraries ax)` alone suffices downstream. `mdx` stanzas still list the `ax.*` libraries explicitly (the toplevel does not see re-exports).

## 3. Canonical Idioms
- **`t`-last pipes:** `App.create () |> App.use mw |> App.get "/path" handler`; `Response.text "hi" |> Response.with_cookie c |> Session.commit ~secret s resp`.
- **Applicative extractors:** `Extract.handle (let+ (Params.int "id") and+ (Query.int "page") in ...)` or `Extract.run` + `match`; errors render via `Extract.error_response` (400/413).
- **In-memory tests:** `Ax.Test.client app` then `Ax.Test.get/post_form/…` — stateful cookie jar, no sockets. Note: `Ax.Test.client` does NOT replace socket-level or wire-protocol tests when changes affect `io/`, `http1/`, or `ws/`.
- **Sessions:** `Ax_crypto.Session.load ~secret ctx` → mutate → `Session.commit ~secret s resp`; or `Session.middleware ~secret ()` with `Session.from_context`/`update_context` (Set-Cookie only when dirty).

## 4. Build & Contract Workflow
1. **High-Level API First:** Design and review top-level user ergonomics (`lib/`, `core/`, `extract/`, `middleware/`, `ws/`) early, validating the final API shape against lower-level capabilities.
2. **Boundary Contracts & Acceptance Tests:** Write `.mli` interfaces, explicit boundary contracts (enforced via types, validation, selective assertions, and tests per `.agents/skills/paired-contracts/SKILL.md`), and acceptance tests alongside the contracts.
3. **Implementation:** Implement boxes against the contracts, keeping changes minimal and preserving measured hot paths (see `.agents/skills/code-audit/SKILL.md` §2.1).
4. **Verification Gates:** Run the full verification suite (`just gate`) and relevant unit, property, and integration tests per `.agents/skills/ocaml-testing/SKILL.md`.

## 5. Formatting & Verification Gates
- `dune fmt` must stay clean: `.ocamlformat` is `version = 0.30.0`, `profile = janestreet`. Every `(** ... *)` docstring goes **above** its `type`/`val` with a blank line before it (Warning 50 otherwise). `dune fmt` modifies files in place — run it, inspect `jj diff`, and verify the final tree is clean.
- Gates before commit (`just gate`): `dune fmt` → `dune build @check` → `dune build @all @runtest` (unit + `ppx_expect` + `QCheck` + `mdx` + examples).
- **Snapshot promotion:** Never auto-promote `.corrected` files blindly. Inspect diffs first and promote only intentional changes; an unexpected snapshot diff may indicate a regression.
- Standard OCaml 5.5 only: no OxCaml syntax (`@@ portable`, `@ local`, `exclave_`, `[@zero_alloc]`, unboxed types) outside the `oxcaml` workspace.

## 6. Referenced Skills
- `.agents/skills/paired-contracts/SKILL.md` — Boundary contracts and selective enforcement across module seams.
- `.agents/skills/ocaml-testing/SKILL.md` — Test selection, `ppx_expect` snapshots, and `QCheck` suites in `test/`.
- `.agents/skills/layer-descent/SKILL.md` — Controlled box decomposition and descent checklist.
- `.agents/skills/ax-perf-analysis/SKILL.md` — Allocation attribution, performance analysis, and benchmarking.
- `.agents/skills/code-audit/SKILL.md` — Structural, anti-bloat, and hot-path preservation audit.
- `.agents/skills/oxcaml-idioms/SKILL.md` — OxCaml syntax/unboxed-layout rules (`oxcaml` workspace only).

## 7. Shell Environment (`fish`)
- The host interactive shell is **`fish`**, NOT `bash`/`sh`.
- Prefer `just` recipes (`just check`, `just pkg <dir>`, `just test-only <file>`, `just bench`, `just gate`, `just advance "<msg>"`) for build and test commands.
- When running shell commands directly:
  - Never use `VAR=val cmd` prefix assignment (use `env VAR=val cmd`), `$(...)` (use `(...)`), or POSIX heredocs (`<< 'EOF'`).
  - For complex pipelines, loops, or multi-step scripts, wrap them in `bash -c '...'`.

## 8. Version Control (`jj`)
- Use Jujutsu (`jj`) as the source of truth for repository state and change management.
- Before editing, inspect `jj status`, `jj log -n 5`, and the current workspace.
- Do not assume Git branches, commits, or working-tree semantics.
- Do not discard, overwrite, or absorb unrelated user changes.
- Before completing work, inspect `jj diff`, `jj diff --stat`, `jj status`, and `jj log -n 5`.
- Do not create commits, move bookmarks, or change workspaces unless the task requires it.
