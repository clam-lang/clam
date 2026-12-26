Names that ninja or the shell would read as something else:

  $ mkdir 'a b$c:d'
  $ echo 'int two() { return 2; }' > 'a b$c:d/it is.clm'
  $ cat > 'a b$c:d/main $x.clm' <<'EOF'
  > module other = #include "it is";
  > int main() { return other::two(); }
  > EOF
  $ build() { clam build "$@" --build-dir "it's \$y:z" -D 'UNUSED=a $b' 'a b$c:d/main $x.clm'; }
  $ build
  $ "./it's \$y:z/main \$x"
  [2]
  $ build -v 2>&1 | grep -v Entering
  ninja: no work to do.

What ninja has no way to write is an error, and nothing is made:

  $ echo 'int main() { return 0; }' > 'a|b.clm'
  $ clam build 'a|b.clm'
  clam: ninja cannot take a path with a `|` or a line break in it: `target/a|b/a|b-7dba5a12.c`
  [2]
  $ cp 'a|b.clm' main.clm
  $ clam build -D 'UNUSED=a
  > b' main.clm
  clam: ninja cannot take a command with a line break in it: `-DUNUSED=a
  b`
  [2]
  $ test ! -e target
