#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
eval "$(opam env --switch=5.4.0-ox9)"
exec ./bench/compare/run_compare.sh --targets ax --duration 10s --connections 64 --threads 4
