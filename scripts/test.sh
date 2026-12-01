#!/usr/bin/env bash
# Run every test suite through Cabal.
#
# `dynamecs.cabal` is committed and is the source of truth; this needs the dev
# shell for GHC and cabal-install (or use `nix build .#full`, which does the
# same thing through the flake).
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

if [ ! -f dynamecs.cabal ]; then
  echo "dynamecs.cabal is missing from the repo root" >&2
  exit 1
fi

cabal test all --test-show-details=direct "$@"
