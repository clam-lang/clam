A module that is written in a file can have includes. They are read, compiled and
followed as those of the file are.

  $ mkdir parts
  $ cat > parts/shape.clm <<EOF
  > int sides() { return 4; }
  > EOF
  $ cat > main.clm <<EOF
  > module outer {
  >     module inner {
  >         module shape = #include "parts/shape";
  >     }
  >     int twice() { return 2 * inner::shape::sides(); }
  > }
  > int main() { return outer::twice() - 8; }
  > EOF
  $ build() { clam build -v -j1 main.clm 2>&1 | grep -v Entering; }
  $ build
  [1/8] clamc main.clm
  [2/8] clamc parts/shape.clm
  [3/8] clamc --runtime-header
  [4/8] clamc --runtime
  [5/8] clang target/main/main-3c4f3b90.c
  [6/8] clang target/main/shape-7579c626.c
  [7/8] clang target/main/runtime.c
  [8/8] link target/main/main
  $ ./target/main/main

A change to the file that is included is found:

  $ sed 's/4/3/' parts/shape.clm > new && mv new parts/shape.clm
  $ build
  [1/5] clamc main.clm
  [2/4] clamc parts/shape.clm
  [3/4] clang target/main/shape-7579c626.c
  [4/4] link target/main/main
  $ ./target/main/main
  [254]

So is an interface that is new:

  $ echo 'int sides(int n);' > parts/shape.clmi
  $ clamc -fsyntax-only main.clm
  error: this function takes 1 argument but 0 arguments were supplied
      ┌─ main.clm:5:30
    5 │      int twice() { return 2 * inner::shape::sides(); }
      │                               ^^^^^^^^^^^^^^^^^^^^^ expected 1, found 0
      = note: the function has type `int(int)`
  [2]

A functor can be applied in it, also if nothing at the top of the file does. The
file of the applications is a part of the plan then:

  $ cat > main.clm <<EOF
  > module type Any { type Key; }
  > module cell(elem : Any) { int made = 0; }
  > module outer {
  >     module ints { type Key = int; }
  >     module inner {
  >         module a = cell(ints);
  >     }
  > }
  > int main() { return outer::inner::a::made; }
  > EOF
  $ build
  [1/4] clamc main.clm
  [2/4] clang target/main/main-3c4f3b90.c
  [3/4] clang target/main/main-3c4f3b90.functors.c
  [4/4] link target/main/main
  $ ./target/main/main

A `main` in it is a function like any other, and no program starts there:

  $ cat > main.clm <<EOF
  > module only {
  >     int main() { return 0; }
  > }
  > EOF
  $ clam build main.clm
  error: `main` function not found
      = in main.clm
  [2]
