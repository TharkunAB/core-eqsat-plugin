#!/usr/bin/env bash
# Benchmark compile time, object size, and Core AST size for Core.EqSat.Plugin.
#
# Usage:
#   GHC=/path/to/ghc ./bench/run_aegraph_bench.sh
set -euo pipefail

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
REPO_DIR=$(cd -- "$SCRIPT_DIR/.." && pwd)
cd "$REPO_DIR"

GHC="${GHC:-$(command -v ghc)}"
GHC_VER=$("$GHC" --numeric-version)
TMPDIR=$(mktemp -d)
trap 'rm -rf "$TMPDIR"' EXIT

# Build the plugin library with the selected compiler.
cabal build -w "$GHC" lib:core-eqsat-plugin >/dev/null

# Locate local and Cabal store package databases directly to exclude cabal exec startup overhead.
LOCAL_DB=$(find "$REPO_DIR/dist-newstyle/packagedb" -maxdepth 1 -type d -name "ghc-${GHC_VER}*" | head -n 1)
STORE_DB=$(find "${HOME}/.cabal/store" -maxdepth 2 -type d -path "*/ghc-${GHC_VER}*/package.db" | head -n 1)

if [[ -z "$LOCAL_DB" ]]; then
  echo "ERROR: could not locate dist-newstyle package database for ghc-${GHC_VER}" >&2
  exit 1
fi

DB_FLAGS=(-no-user-package-db)
if [[ -n "$STORE_DB" ]]; then
  DB_FLAGS+=(-package-db "$STORE_DB")
fi
DB_FLAGS+=(-package-db "$LOCAL_DB" -hide-all-packages -package base)

run_mode() {
  local label="$1"
  shift
  local total_ms=0
  local runs=3
  local stats_line=""
  local obj_bytes=0
  local simpl_lines=0
  for i in $(seq 1 $runs); do
    local outdir="$TMPDIR/${label// /_}_$i"
    mkdir -p "$outdir"
    local t0 t1
    t0=$(date +%s%3N)
    if ! "$GHC" "${DB_FLAGS[@]}" -c -fforce-recomp -outputdir "$outdir" "$@" bench/AEGraphBench.hs \
      >"$outdir/stdout.txt" 2>"$outdir/stderr.txt"; then
      cat "$outdir/stderr.txt" >&2
      exit 1
    fi
    t1=$(date +%s%3N)
    total_ms=$((total_ms + (t1 - t0)))
    stats_line=$(grep '\[AEGraph\]' "$outdir/stderr.txt" || true)
    obj_bytes=$(stat -c%s "$outdir/AEGraphBench.o")
  done
  local avg_ms=$((total_ms / runs))
  local dumpdir="$TMPDIR/${label// /_}_dump"
  mkdir -p "$dumpdir"
  simpl_lines=$("$GHC" "${DB_FLAGS[@]}" -c -fforce-recomp -ddump-simpl -dsuppress-all -outputdir "$dumpdir" "$@" bench/AEGraphBench.hs 2>/dev/null | wc -l)
  printf "%-24s  avg_compile=%4dms  obj=%6dB  simpl_lines=%4d  %s\n" \
    "$label" "$avg_ms" "$obj_bytes" "$simpl_lines" "$stats_line"
}

echo "=== Core.EqSat.Plugin Benchmark (AEGraphBench.hs, 24 functions, 3-run avg) ==="
run_mode "-O0 baseline"          -O0
run_mode "-O0 + AEGraph"         -O0 -package core-eqsat-plugin -dcore-lint -fplugin=Core.EqSat.Plugin -fplugin-opt=Core.EqSat.Plugin:stats
run_mode "-O1 baseline"          -O1
run_mode "-O1 + AEGraph"         -O1 -package core-eqsat-plugin -dcore-lint -fplugin=Core.EqSat.Plugin -fplugin-opt=Core.EqSat.Plugin:stats
