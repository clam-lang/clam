What a build compiles again after a change.

  $ cat > limit.h <<EOF
  > #define LIMIT 3
  > static int extra(void) { return 0; }
  > EOF
  $ cat > shape.c6i <<EOF
  > int area(int n);
  > EOF
  $ cat > shape.c6 <<EOF
  > int area(int n) { return n * n; }
  > EOF
  $ cat > open.c6 <<EOF
  > int twice(int n) { return n + n; }
  > EOF
  $ cat > main.c6 <<EOF
  > module shape = #include "shape";
  > module open = #include "open";
  > module limit = #include "limit.h";
  > int main() { return shape::area(limit::LIMIT) + open::twice(1) + limit::extra(); }
  > EOF
  $ build() { c6 build -v -j1 main.c6 2>&1 | grep -v Entering; }

Everything, and then nothing:

  $ build
  [1/9] c6c main.c6
  [2/9] c6c shape.c6
  [3/9] c6c open.c6
  [4/9] c6c --runtime
  [5/9] cc target/main/main-35f923f5.c
  [6/9] cc target/main/shape-093e1375.c
  [7/9] cc target/main/open-e1d6f7c4.c
  [8/9] cc target/main/runtime.c
  [9/9] link target/main/main
  $ build
  ninja: no work to do.
  $ ./target/main/main
  [11]

A body, in a module with an interface and in one without:

  $ echo 'int area(int n) { return n; }' > shape.c6
  $ build
  [1/3] c6c shape.c6
  [2/3] cc target/main/shape-093e1375.c
  [3/3] link target/main/main
  $ echo 'int twice(int n) { return 2 * n; }' > open.c6
  $ build
  [1/5] c6c main.c6
  [2/4] c6c open.c6
  [3/4] cc target/main/open-e1d6f7c4.c
  [4/4] link target/main/main
  $ ./target/main/main
  [5]

A comment, which changes no C:

  $ echo '// A comment.' >> open.c6
  $ build
  [1/5] c6c main.c6
  [2/4] c6c open.c6

An interface:

  $ echo 'int other();' >> shape.c6i
  $ echo 'int other() { return 0; }' >> shape.c6
  $ build
  [1/5] c6c main.c6
  [2/4] c6c shape.c6
  [3/4] cc target/main/shape-093e1375.c
  [4/4] link target/main/main

A C header: a macro, and then a function's body, which is not in the C of ours
that includes it:

  $ sed 's/LIMIT 3/LIMIT 4/' limit.h > new.h && mv new.h limit.h
  $ build
  [1/3] c6c main.c6
  [2/3] cc target/main/main-35f923f5.c
  [3/3] link target/main/main
  $ ./target/main/main
  [6]
  $ sed 's/return 0/return 100/' limit.h > new.h && mv new.h limit.h
  $ build
  [1/3] c6c main.c6
  [2/3] cc target/main/main-35f923f5.c
  [3/3] link target/main/main
  $ ./target/main/main
  [106]
  $ build
  ninja: no work to do.

An interface that is new, and one that is gone:

  $ echo 'int twice(int n);' > open.c6i
  $ build
  [1/5] c6c main.c6
  [2/4] c6c open.c6
  $ rm open.c6i
  $ build
  [1/5] c6c main.c6
  [2/4] c6c open.c6

An option:

  $ c6 build -v -j1 -DUNUSED main.c6
  [1/7] c6c main.c6
  [2/7] c6c shape.c6
  [3/6] c6c open.c6
  [4/5] cc target/main/main-35f923f5.c
  [5/5] link target/main/main

An error does not stop the others, and is reported once:

  $ echo 'type Bad = missing; int twice(int n) { return n; }' > open.c6
  $ echo 'int area(int n) { return unknown; } int other() { return 0; }' > shape.c6
  $ c6 build -j1 main.c6
  error: cannot find `unknown` in this scope
      ┌─ shape.c6:1:26
    1 │  int area(int n) { return unknown; } int other() { return 0; }
      │                           ^^^^^^^ not found in this scope
  error: cannot find `missing` in this scope
      ┌─ open.c6:1:12
    1 │  type Bad = missing; int twice(int n) { return n; }
      │             ^^^^^^^ not found in this scope
  [2]

A module that is no longer included is not compiled:

  $ echo 'int main() { return 0; }' > main.c6
  $ build
  [1/3] c6c main.c6
  [2/3] cc target/main/main-35f923f5.c
  [3/3] link target/main/main
