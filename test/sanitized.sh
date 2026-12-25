#!/bin/sh
# Runs the tests with a C compiler that adds the address and undefined behaviour
# sanitizers to every program, so that one that uses memory wrongly fails even if
# it prints what is expected. It is for Linux.
set -eu
cd "$(dirname "$0")/.."

dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
mkdir "$dir/bin"
cat > "$dir/bin/cc" <<EOF
#!/bin/sh
exec $(command -v cc) "\$@" -fsanitize=address,undefined -fsanitize-address-use-after-scope
EOF
chmod +x "$dir/bin/cc"

# Dune does not know that the compiler is another one, so it must not reuse the
# results of a plain run.
PATH="$dir/bin:$PATH" ASAN_OPTIONS=detect_leaks=0 DUNE_CACHE=disabled \
  dune runtest --root . --build-dir "$dir/build"
