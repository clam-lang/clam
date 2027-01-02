`clam check` compiles each module to C, and runs no C compiler on it:

  $ cat > main.clm <<EOF
  > module other = #include "other";
  > int main() { return other::two(); }
  > EOF
  $ echo 'int two() { return 2; }' > other.clm
  $ check() { clam check -v -j1 "$@" 2>&1 | grep -v Entering; }
  $ check main.clm
  [1/2] clamc main.clm
  [2/2] clamc other.clm
  $ check main.clm
  ninja: no work to do.
  $ ls target/main | grep -v clm | grep '\.o$'
  [1]
  $ test ! -e target/main/main

A build goes on from there:

  $ clam build -v -j1 main.clm 2>&1 | grep -v Entering
  [1/6] clamc --runtime-header
  [2/6] clamc --runtime
  [3/6] clang target/main/main-3c4f3b90.c
  [4/6] clang target/main/other-f4be0e34.c
  [5/6] clang target/main/runtime.c
  [6/6] link target/main/main
  $ check main.clm
  ninja: no work to do.

Only what changed is checked again:

  $ echo 'int two() { return 1 + 1; }' > other.clm
  $ check main.clm
  [1/2] clamc main.clm
  [2/2] clamc other.clm

It reports the errors of every module:

  $ echo 'int two() { return a; }' > other.clm
  $ echo 'module other = #include "other"; int main() { return b; }' > main.clm
  $ clam check -j1 main.clm
  error: cannot find `b` in this scope
      ┌─ main.clm:1:54
    1 │  module other = #include "other"; int main() { return b; }
      │                                                       ^ not found in this scope
  error: cannot find `a` in this scope
      ┌─ other.clm:1:20
    1 │  int two() { return a; }
      │                     ^ not found in this scope
  [2]
  $ clam check -j1 main.clm 2>&1 | grep -c '^error'
  2

One without a `main` is not a program:

  $ echo 'int f() { return 1; }' > none.clm
  $ clam check none.clm
  error: `main` function not found
      = in none.clm
  [2]
