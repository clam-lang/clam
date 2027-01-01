#!/bin/sh
# Parses the Core that the tests expect and fails if a tree holds an ERROR or
# MISSING node.
set -eu
cd "$(dirname "$0")/.."

files=$(find ../../test/cases/codegen -type f -name '*.clmcore' | sort)

if [ -z "$files" ]; then
  echo "no files to parse"
  exit 1
fi
total=$(echo "$files" | wc -l | tr -d ' ')
status=0
output=$(echo "$files" | xargs tree-sitter parse --quiet 2>&1) || status=$?
failed=$(echo "$output" | grep -E 'ERROR|MISSING' || true)
if [ -n "$failed" ]; then
  echo "$failed"
  echo "$(echo "$failed" | wc -l | tr -d ' ') of $total files have an ERROR or MISSING node"
  exit 1
fi
if [ "$status" -ne 0 ]; then
  echo "$output"
  echo "tree-sitter could not parse the files"
  exit 1
fi
echo "$total files parsed, none with an ERROR or MISSING node"
