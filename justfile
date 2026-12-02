set shell := ["bash", "-euo", "pipefail", "-c"]

# List available recipes
default:
    @just --list

# Fast inner loop (< 1s): typecheck all boxes without running slow E2E socket tests
check:
    dune build @check

# Surgical build + test for a single box or package (e.g. `just pkg io` or `just pkg html`)
pkg dir:
    dune build {{dir}}/
    dune runtest {{dir}}/

# Run a single test partition (e.g. `just test-only test_poller.ml`)
test-only file:
    dune build test/
    cd test && ../_build/default/test/.test_ax.inline-tests/inline-test-runner.exe inline-test-runner test_ax -only-test {{file}}

# Run benchmarks (ops/sec, ns/op, words/op)
bench:
    dune build @bench

# Format OCaml code (ocamlformat 0.30.0)
fmt:
    dune fmt

# Full pre-commit & oxcaml-handoff verification gate
gate:
    dune shutdown || true
    dune fmt
    dune build @check
    dune build @all @runtest

# Advance main bookmark after `just gate` passes
advance msg:
    jj describe -m "{{msg}}"
    jj bookmark set main -r @
    jj new main
    jj log -n 5

