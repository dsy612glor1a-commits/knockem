#!/usr/bin/env bash
set -euo pipefail

PRESET="${1:-river-deep}"
ITERS="${2:-30}"
WARMUP="${3:-3}"

echo "[1/3] Building release native binary..."
dune build --profile=release bin/main.exe
BIN="_build/default/bin/main.exe"

echo ""
echo "[2/3] Running orthogonal ablation table (${PRESET}, iters=${ITERS}, warmup=${WARMUP})..."
"$BIN" --mode ablation --preset "$PRESET" --iters "$ITERS" --warmup "$WARMUP"

if command -v perf >/dev/null 2>&1; then
  echo ""
  echo "[3/3] Running Linux perf stat on pure hot loops (--no-br)..."
  EVENTS="cycles,instructions,cache-references,cache-misses,LLC-loads,LLC-load-misses,L1-dcache-loads,L1-dcache-load-misses,branch-instructions,branch-misses"
  for V in aos_linear soa_cfr soa_sil_frb soa_full; do
    echo ""
    echo "--- perf stat: ${PRESET} / ${V} ---"
    perf stat -e "$EVENTS" \
      "$BIN" --mode perf-target --preset "$PRESET" --variant "$V" \
      --iters "$ITERS" --warmup "$WARMUP" --no-br
  done
else
  echo ""
  echo "[3/3] 'perf' not found in PATH (skipping Linux PMU counters)."
fi
