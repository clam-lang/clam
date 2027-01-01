#!/bin/sh
# Checks both grammars: that `src/` is what `tree-sitter generate` gives, that
# their tests pass, and that they read the programs and the Core of the compiler's
# tests.
set -eu
cd "$(dirname "$0")"

# `native` is the JavaScript of tree-sitter itself, so Node is not needed.
committed=$(mktemp -d)
trap 'rm -r "$committed"' EXIT

for grammar in tree-sitter-clam tree-sitter-clam-core; do
  cp -r "$grammar/src" "$committed/$grammar"
  (cd "$grammar" && tree-sitter generate --js-runtime native)
  if ! diff -r "$committed/$grammar" "$grammar/src" > /dev/null; then
    echo "$grammar/src was not generated from grammar.js: it is now, so commit it"
    exit 1
  fi
  (cd "$grammar" && tree-sitter test && ./test/accept.sh)
done
