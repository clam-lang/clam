#!/bin/sh
# Parses the Core that the tests expect and fails if a tree holds an ERROR or
# MISSING node.
set -eu
cd "$(dirname "$0")/.."

files=$(find ../../test/cases/codegen -type f -name '*.clmcore' | sort)

total=$(echo "$files" | wc -l | tr -d ' ')
failed=$(echo "$files" | xargs tree-sitter parse --quiet 2>/dev/null | grep -E 'ERROR|MISSING' || true)
if [ -n "$failed" ]; then
  echo "$failed"
  echo "$(echo "$failed" | wc -l | tr -d ' ') of $total files have an ERROR or MISSING node"
  exit 1
fi
echo "$total files parsed, none with an ERROR or MISSING node"
