#!/bin/sh
# Parses every program the reference parser accepts and fails if a tree holds
# an ERROR or MISSING node. Extra directories of cases can be given as arguments.
set -eu
cd "$(dirname "$0")/.."
root=../..

clean_cases() {
  [ -d "$1" ] || return 0
  find "$1" -type f \( -name '*.clm' -o -name '*.clmi' \) | sort | while read -r f; do
    [ -e "${f%.*}.stderr" ] || echo "$f"
  done
}

files=$(
  clean_cases "$root/test/cases/syntax"
  clean_cases "$root/test/cases/c-testsuite"
  clean_cases "$root/examples/wordcount"
  for dir in "$@"; do clean_cases "$dir"; done
)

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
