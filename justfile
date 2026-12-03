set shell := ["bash", "-euo", "pipefail", "-c"]

# List available recipes
default:
    @just --list

# Fast inner loop (< 1s): typecheck all boxes and verify -zero-alloc-check
check:
    dune build @check

# Surgical build + test for a single box or package (e.g. `just pkg io` or `just pkg ws`)
pkg dir:
    dune build {{dir}}/
    dune runtest {{dir}}/

# Run a single test partition (e.g. `just test-only test_poller.ml` or `just test-only test_io.ml:1911`)
test-only file:
    #!/usr/bin/env bash
    set -euo pipefail
    dune build test/
    f="{{file}}"
    base="${f%%:*}"
    if [ -f "test/unit/$base" ]; then
      d=unit; lib=test_ax_unit
    else
      d=e2e; lib=test_ax_e2e
    fi
    cd "test/$d"
    "../../_build/default/test/$d/.$lib.inline-tests/inline-test-runner.exe" inline-test-runner "$lib" -only-test "{{file}}"

# Fast unit/protocol tests only (< 3s warm; no multi-domain socket E2E)
test-unit:
    dune build @test/unit/runtest

# Heavy multi-domain socket E2E tests (io server, drain, timeouts)
test-e2e:
    dune build @test/e2e/runtest

# Run full benchmark suite (ops/sec, ns/op, words/op — allow >= 300s for TCP loads)
bench:
    dune build @bench

# Micro benchmarks only: router/http1/pipeline/poller, no TCP sections
bench-micro:
    dune exec bench/bench_ax.exe -- --micro

# Guard against accidental OCamlFormat promotion on OxCaml syntax
fmt:
    @echo "SKIP: do not run dune fmt on oxcaml (protects OxCaml mode/unboxed syntax)"

# Full pre-commit verification gate (OxCaml-safe: no dune fmt)
gate:
    dune shutdown || true
    dune build @check
    dune build @all @runtest
    dune build -p ax @runtest
    dune build @install

# Advance oxcaml bookmark after `just gate` passes (blocks if *.corrected files exist)
advance msg:
    #!/usr/bin/env bash
    set -euo pipefail
    corrected=$(find . -name '*.corrected' -not -path './_build/*' -not -path './.jj/*' -not -path './.git/*' -print)
    if [ -n "$corrected" ]; then
      echo "error: unpromoted .corrected files found; inspect and promote/remove them first:" >&2
      echo "$corrected" >&2
      exit 1
    fi
    jj describe -m "{{msg}}"
    jj bookmark set oxcaml -r @
    jj new oxcaml
    jj log -n 5
