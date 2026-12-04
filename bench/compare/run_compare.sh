#!/usr/bin/env bash
# Cross-framework HTTP benchmark harness for ax.
#
# Runs one server at a time (ax / axum / gin / hono) on an ephemeral port,
# health-checks it, warms up, then measures /plaintext, /json, /users/42
# with `oha`. Prints a Markdown table to stdout.
#
# Usage:
#   nix develop ./bench/compare -c ./bench/compare/run_compare.sh \
#     [--duration 10s] [--connections 64] [--threads 4] [--targets ax,rust,go,ts]
#
# Requires on PATH: oha, python3, and the target toolchains (cargo, go, bun).
# The ax server is built with the opam-installed `ax`/`ax-yojson` via ocamlfind.

set -euo pipefail

DURATION=10s
CONNECTIONS=64
THREADS=4
WARMUP=2s
TARGETS=ax,rust,go,ts
SKIP_BUILD=0

while [ $# -gt 0 ]; do
  case "$1" in
    --duration) DURATION="$2"; shift 2 ;;
    --connections) CONNECTIONS="$2"; shift 2 ;;
    --threads) THREADS="$2"; shift 2 ;;
    --warmup) WARMUP="$2"; shift 2 ;;
    --targets) TARGETS="$2"; shift 2 ;;
    --skip-build) SKIP_BUILD=1; shift ;;
    -h|--help) sed -n '2,15p' "$0"; exit 0 ;;
    *) echo "run_compare: unknown flag $1" >&2; exit 2 ;;
  esac
done

HERE="$(cd "$(dirname "$0")" && pwd)"
BUILD_DIR="$HERE/.build"
mkdir -p "$BUILD_DIR"

need() {
  command -v "$1" >/dev/null 2>&1 || {
    echo "run_compare: missing tool '$1' — run under 'nix develop ./bench/compare'" >&2
    exit 1
  }
}
need oha
need python3

# Pick an ephemeral loopback port.
free_port() {
  python3 - <<'PY'
import socket
s = socket.socket()
s.bind(("127.0.0.1", 0))
print(s.getsockname()[1])
s.close()
PY
}

# Poll /plaintext until the server answers or the deadline passes.
wait_health() {
  local port="$1" deadline=$((SECONDS + 30))
  while [ "$SECONDS" -lt "$deadline" ]; do
    if python3 - "$port" <<'PY' 2>/dev/null
import sys, urllib.request
try:
    urllib.request.urlopen(f"http://127.0.0.1:{sys.argv[1]}/plaintext", timeout=1)
    sys.exit(0)
except Exception:
    sys.exit(1)
PY
    then return 0; fi
    sleep 0.2
  done
  return 1
}

# oha text output -> "req/sec p50_ms p99_ms" (units normalized to ms).
oha_stats() {
  local port="$1" path="$2" out rps p50 p99
  out="$(oha --no-tui -z "$DURATION" -c "$CONNECTIONS" \
        --worker-threads "$THREADS" \
        "http://127.0.0.1:${port}${path}" 2>&1)" || {
    echo "oha failed for ${path}:" >&2
    printf '%s\n' "$out" >&2
    return 1
  }
  rps="$(printf '%s\n' "$out" | awk -F: '/Requests\/sec/{gsub(/[^0-9.]/,"",$2); print $2}')"
  # oha prints "  50.00% in 0.0778 ms" style lines.
  p50="$(printf '%s\n' "$out" | awk '$1=="50.00%"{print $3, $4}')"
  p99="$(printf '%s\n' "$out" | awk '$1=="99.00%"{print $3, $4}')"
  printf '%s %s %s\n' "${rps:-0}" "$(to_ms $p50)" "$(to_ms $p99)"
}

# Normalize oha latency (value + unit: us/ms/s) to milliseconds.
to_ms() {
  local v="$1" u="$2"
  case "$u" in
    ns) awk -v x="$v" 'BEGIN{printf "%.3f", x/1e6}' ;;
    us|µs) awk -v x="$v" 'BEGIN{printf "%.3f", x/1e3}' ;;
    ms) awk -v x="$v" 'BEGIN{printf "%.3f", x}' ;;
    s|m|h) awk -v x="$v" -v u="$u" 'BEGIN{m=(u=="s")?1000:(u=="m")?60000:3600000; printf "%.3f", x*m}' ;;
    *) echo "0.000" ;;
  esac
}

# RSS of a pid and its children, in MB.
rss_mb() {
  ps -o rss= -p "$1" --ppid "$1" 2>/dev/null | awk '{s+=$1} END{printf "%.1f", s/1024}'
}

build_ax() {
  [ "$SKIP_BUILD" = 1 ] && return 0
  need ocamlfind
  # Build inside .build/ so ocamlopt's .cmi/.cmx/.o intermediates stay ignored.
  (cd "$BUILD_DIR" && ocamlfind ocamlopt -package ax,ax-yojson -linkpkg \
    "$HERE/ax_server.ml" -o ax_server)
}

build_rust() {
  [ "$SKIP_BUILD" = 1 ] && return 0
  need cargo
  (cd "$HERE/rust_axum" && cargo build --release --quiet)
}

build_go() {
  [ "$SKIP_BUILD" = 1 ] && return 0
  need go
  (cd "$HERE/go_gin" && go mod tidy && go build -o "$BUILD_DIR/gin_server" .)
}

build_ts() {
  [ "$SKIP_BUILD" = 1 ] && return 0
  need bun
  (cd "$HERE/ts_hono" && bun install --silent)
}

start_server() {
  local name="$1" port="$2"
  case "$name" in
    ax)   PORT="$port" "$BUILD_DIR/ax_server" & ;;
    rust) PORT="$port" "$HERE/rust_axum/target/release/axum-bench" & ;;
    go)   PORT="$port" GOMAXPROCS=4 "$BUILD_DIR/gin_server" & ;;
    ts)   PORT="$port" bun "$HERE/ts_hono/index.ts" & ;;
  esac
  SERVER_PID=$!
}

stop_server() {
  [ -n "${SERVER_PID:-}" ] || return 0
  kill "$SERVER_PID" 2>/dev/null || true
  for _ in 1 2 3 4 5; do
    kill -0 "$SERVER_PID" 2>/dev/null || break
    sleep 0.2
  done
  kill -9 "$SERVER_PID" 2>/dev/null || true
  wait "$SERVER_PID" 2>/dev/null || true
  SERVER_PID=
}
trap stop_server EXIT

run_target() {
  local name="$1" label="$2"
  local port; port="$(free_port)"
  start_server "$name" "$port"
  if ! wait_health "$port"; then
    echo "run_compare: $label failed healthcheck on port $port" >&2
    stop_server
    return 1
  fi
  # 2s warmup on /plaintext (output discarded).
  oha --no-tui -z "$WARMUP" -c "$CONNECTIONS" \
    --worker-threads "$THREADS" \
    "http://127.0.0.1:${port}/plaintext" >/dev/null 2>&1 || true
  local rss; rss="$(rss_mb "$SERVER_PID")"
  local ep path stats rps p50 p99
  for ep in plaintext json users42; do
    case "$ep" in
      plaintext) path=/plaintext ;;
      json)      path=/json ;;
      users42)   path=/users/42 ;;
    esac
    stats="$(oha_stats "$port" "$path")"
    rps="$(echo "$stats" | awk '{print $1}')"
    p50="$(echo "$stats" | awk '{print $2}')"
    p99="$(echo "$stats" | awk '{print $3}')"
    printf '| %s | `%s` | %s | %s | %s | %s |\n' \
      "$label" "$path" "$rps" "$p50" "$p99" "$rss"
  done
  stop_server
}

echo "| Target | Endpoint | req/sec | p50 (ms) | p99 (ms) | RSS (MB) |"
echo "|---|---|---:|---:|---:|---:|"

OCAML_VERSION="$(ocamlfind ocamlopt -version 2>/dev/null || ocamlopt -version 2>/dev/null || echo unknown)"

case ",$TARGETS," in *,ax,*)    build_ax    && run_target ax    "ax (OCaml ${OCAML_VERSION}, 4 workers)" ;; esac
case ",$TARGETS," in *,rust,*) build_rust  && run_target rust  "rust (axum + tokio, 4 workers)" ;; esac
case ",$TARGETS," in *,go,*)   build_go    && run_target go    "go (gin, GOMAXPROCS=4)" ;; esac
case ",$TARGETS," in *,ts,*)   build_ts    && run_target ts    "ts (hono on bun)" ;; esac
