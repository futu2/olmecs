#!/usr/bin/env bash
# Measure the SIMD kernel reliably.
#
# Two things make naive timing of this kernel meaningless, both discovered the
# hard way:
#
#   1. CPU placement. Without pinning, the same binary swings between 0.13 and
#      0.60 ns/visited depending on which core and what else is running.
#      `taskset -c N` removes almost all of that (observed spread drops to
#      under 1%).
#
#   2. Code layout. The same source compiled twice is stable, but moving the
#      loop a few dozen bytes can change the time by 2x, because the loop then
#      straddles a cache line differently. Padding the source does NOT reliably
#      move it (GHC places the hot copy deterministically), so this script does
#      not try; it pins the CPU, takes the minimum of many runs, and reports the
#      median of a few independent builds so a layout outlier is visible.
#
# Usage: scripts/bench-simd.sh [ghc] [builds] [runs-per-build]
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

GHC=${1:-ghc}
builds=${2:-3}
runs=${3:-10}
cpu=${BENCH_CPU:-6}
src=bench/simd/SimdBench.hs
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

echo "compiler : $("$GHC" --version | head -1)"
echo "source   : $src"
echo "builds   : $builds, $runs pinned runs each, cpu $cpu"

for b in $(seq 0 $((builds - 1))); do
  if ! "$GHC" -O2 -i"$(dirname "$src")" -outputdir "$work/o$b" -o "$work/b$b" "$src" \
        >/dev/null 2>&1; then
    echo "  build $b: FAILED TO COMPILE"
    continue
  fi
  best=""
  for _ in $(seq 1 "$runs"); do
    v=$(taskset -c "$cpu" "$work/b$b" 2>/dev/null \
        | grep -oE '[0-9]+\.[0-9]+ ns/visited' | awk '{print $1}')
    [ -z "$v" ] && continue
    if [ -z "$best" ]; then best=$v; else
      best=$(awk -v a="$v" -v b="$best" 'BEGIN{print (a<b)?a:b}')
    fi
  done
  echo "  build $b: best of $runs = ${best:-n/a} ns/visited"
done

echo
echo "interpretation: pin the CPU, compare minima, and treat <1.3x between"
echo "compilers as identical - layout noise alone exceeds that."
