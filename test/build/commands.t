The compiler takes one module.

  $ echo 'int f() { return 1; }' > f.c6
  $ c6c f.c6 | grep 'return 1'
      return 1;
  $ c6c f.c6 -o f.c --depfile f.d && cat f.d
  f.c: \
    f.c6
  $ ls
  f.c
  f.c6
  f.d
  $ c6c -fsyntax-only f.c6
  $ c6c
  c6c: there is no file to compile
  [2]
  $ c6c --runtime f.c6
  c6c: `--runtime` takes no file
  [2]

What is already there keeps its time:

  $ touch -t 200001010000 f.c old && c6c f.c6 -o f.c && test ! f.c -nt old

A module is compiled without the ones it includes, and has only its own errors
with `--own-errors`:

  $ echo 'module bad = #include "bad"; int g() { return 1; }' > g.c6
  $ echo 'type T = missing;' > bad.c6
  $ c6c g.c6
  error: nothing named `missing` is in scope
      ┌─ bad.c6:1:10
    1 │  type T = missing;
      │           ^^^^^^^ not declared
  [2]
  $ c6c --own-errors g.c6
  [2]

The builder:

  $ c6 build missing.c6
  c6: missing.c6: No such file or directory
  [2]
  $ c6 build f.c6
  error: a program must have a `main` function
      = in f.c6
  [2]
  $ mkdir only && ln -s $(command -v c6c) only/c6c
  $ PATH=$PWD/only $(command -v c6) build f.c6
  c6: `ninja` is not on the PATH
  [2]
  $ echo 'int main() { return 5; }' > five.c6
  $ c6 build five.c6 -o five && ./five
  [5]
  $ c6 run five.c6
  [5]
