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

# Run a single test partition (e.g. `just test-only test_poller.ml`)
test-only file:
    dune build test/
    cd test && ../_build/default/test/.test_ax.inline-tests/inline-test-runner.exe inline-test-runner test_ax -only-test {{file}}

# Run full benchmark suite (ops/sec, ns/op, words/op — allow >= 300s for TCP loads)
bench:
    dune build @bench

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
    @if [ -n "$$(find . -name '*.corrected' -not -path './_build/*')" ]; then \
      echo "ERROR: .corrected snapshot files exist; review and delete before advancing"; \
      find . -name '*.corrected' -not -path './_build/*'; \
      exit 1; \
    fi
    jj describe -m "{{msg}}"
    jj bookmark set oxcaml -r @
    jj new oxcaml
    jj log -n 5
