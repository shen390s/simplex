#!/usr/bin/env bash
# Check that the tree-sitter grammar and the Haskell parser find the same blocks.
#
#   tree-sitter-simplex/test/compare/run.sh [COUNT] [SEED]
#
# Needs ghc (with the simplex dependencies), tree-sitter and python3, as in
# `nix develop .#ci`.  Compares the repository's own .simplex files and COUNT
# generated documents (default 300): the tree-sitter grammar and the Haskell
# parser must find the same blocks, and the grammar must report no error
# nodes.  Then it parses ROBUST_COUNT junk documents (default 300) to check
# that the grammar never crashes or hangs.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(cd "$here/../../.." && pwd)"
count="${1:-300}"
seed="${2:-1}"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

( cd "$root" && ghc -isrc -outputdir "$work/o" -o "$work/DumpBlocks" -v0 \
    "$here/DumpBlocks.hs" )

python3 "$here/gen.py" "$work/gen" "$count" "$seed"

cd "$root/tree-sitter-simplex"
files=( ../doc/Simplex.simplex ../examples/*.simplex ../tests/golden/*.simplex "$work"/gen/*.simplex )
python3 "$here/compare.py" "$work/DumpBlocks" "${files[@]}"

# junk input must never crash or hang the parser
python3 "$here/robust.py" "${ROBUST_COUNT:-300}" "$seed"
