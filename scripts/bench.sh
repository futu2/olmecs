#!/usr/bin/env bash
# Run both pos_vel benchmarks and report the best ns/visited across runs.
#
# `cabal bench` reports Criterion-style statistics; these benchmarks are plain
# timing loops that print their own numbers, so we run the built executables
# directly and take the minimum.
#
# The workload is the real ecs_bench one: two-field Float components and two
# adds per entity, so the numbers are comparable to the Rust frameworks'. The
# README's "best of N" figures come from this script with REPS=20.
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

if [ ! -f dynamecs.cabal ]; then
  echo "dynamecs.cabal is missing from the repo root" >&2
  exit 1
fi

reps=${REPS:-5}

echo "building benchmarks"
cabal build all --enable-benchmarks >/dev/null

bench() {
  # Component names come from flake.nix; `cabal list-bin` needs the
  # `bench:` prefix because a benchmark's Cabal name is not a package name.
  local comp="$1" best=""
  local path
  path=$(cabal list-bin "bench:$comp")
  for _ in $(seq "$reps"); do
    local ns
    ns=$("$path" | grep -o '[0-9.]* ns/visited' | awk '{print $1}')
    if [ -z "$best" ]; then best=$ns; else
      best=$(awk -v a="$ns" -v b="$best" 'BEGIN{print (a<b)?a:b}')
    fi
  done
  echo "$best"
}

echo "dynamecs pos_vel, 10000 entities (1000 with both), 2 x Float, 2 adds, best of $reps:"
printf "  sparse set  : %s ns/visited\n" "$(bench sparse)"
printf "  archetype   : %s ns/visited\n" "$(bench archetype)"
echo
echo "for the hecs comparison: cd ../rust/ecs_bench && cargo run --release -- hecs"
echo "(and 'hecs1' for the old single-Double workload)"
