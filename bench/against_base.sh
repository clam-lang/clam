#!/bin/sh
# Measures this checkout and another commit, and prints how they compare.
#
#     bench/against_base.sh origin/main
#     bench/against_base.sh --json origin/main     what was measured, as JSON
#
# The commit is the last one that this branch has in common with the one given.
# It is built in a worktree of its own, which is removed again. Each is measured
# twice, in turns, so that a machine that is slow for a while seldom slows only
# one of them. That takes about a minute after the builds.
set -eu
cd "$(dirname "$0")/.."
options=
if [ "${1-}" = --json ]; then
  options=--json
  shift
fi
if [ $# -ne 1 ]; then
  echo "usage: $0 [--json] COMMIT" >&2
  exit 2
fi
base=$(git merge-base HEAD "$1")

dir=$(mktemp -d)
clean_up() {
  git worktree remove --force "$dir/base" 2> /dev/null || true
  rm -rf "$dir"
}
trap clean_up EXIT
trap 'exit 130' INT TERM

git worktree add --quiet --detach "$dir/base" "$base" >&2
(cd "$dir/base" && nix develop -c dune build --root . ./bench/bench.exe) >&2
nix develop -c dune build --root . ./bench/bench.exe ./bench/compare.exe >&2

measure() {
  "$1/_build/default/bench/bench.exe" --quota 0.5 --json "$dir/$2.json" >&2
}
measure "$dir/base" base1
measure . head1
measure . head2
measure "$dir/base" base2

# With other programs to compile, more allocation is not the compiler's doing.
git diff --quiet "$base" -- bench || options="$options --benchmarks-changed"

# shellcheck disable=SC2086
./_build/default/bench/compare.exe $options \
  --base "$dir/base1.json,$dir/base2.json" \
  --head "$dir/head1.json,$dir/head2.json"
