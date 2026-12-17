#!/usr/bin/env bash
# Run the batch tests of simplex-ts-mode against the committed tree-sitter
# grammar.  Needs Emacs 29 or newer with tree-sitter support and a C compiler.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
src="$here/../tree-sitter-simplex/src"
lib="$(mktemp -d)"
trap 'rm -rf "$lib"' EXIT

case "$(uname -s)" in
  Darwin) ext=dylib ;;
  *)      ext=so ;;
esac

cc -shared -fPIC -O1 -I "$src" "$src/parser.c" "$src/scanner.c" \
   -o "$lib/libtree-sitter-simplex.$ext"

SIMPLEX_TS_LIB="$lib" emacs --batch -Q -l "$here/simplex-ts-mode-test.el"
