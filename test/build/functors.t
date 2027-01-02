A module that applies a functor has a second C file, with the code of its
applications.

  $ cat > coll.clm <<EOF
  > module type Ord {
  >     type Key;
  >     int compare(Key a, Key b);
  > }
  > module cell(elem : Ord) {
  >     type Cell = struct { elem::Key key; };
  >     bool holds(Cell* c, elem::Key k) { return elem::compare(c.key, k) == 0; }
  > }
  > EOF
  $ cat > int_ord.clm <<EOF
  > type Key = int;
  > int compare(int a, int b) { return a - b; }
  > EOF
  $ cat > other.clmi <<EOF
  > bool five(int n);
  > EOF
  $ cat > other.clm <<EOF
  > module coll = #include "coll";
  > module int_ord = #include "int_ord";
  > module own = coll::cell(int_ord);
  > bool five(int n) {
  >     own::Cell c = { n };
  >     return own::holds(&c, 5);
  > }
  > EOF
  $ cat > main.clm <<EOF
  > module coll = #include "coll";
  > module int_ord = #include "int_ord";
  > module other = #include "other";
  > module a = coll::cell(int_ord);
  > int main() {
  >     a::Cell c = { 5 };
  >     return a::holds(&c, 5) && other::five(5) ? 0 : 1;
  > }
  > EOF
  $ build() { clam build -v -j1 main.clm 2>&1 | grep -v Entering; }
  $ build
  [1/14] clamc main.clm
  [2/14] clamc coll.clm
  [3/14] clamc int_ord.clm
  [4/14] clamc other.clm
  [5/14] clamc --runtime-header
  [6/14] clamc --runtime
  [7/14] clang target/main/main-3c4f3b90.c
  [8/14] clang target/main/main-3c4f3b90.functors.c
  [9/14] clang target/main/coll-e11a2501.c
  [10/14] clang target/main/int_ord-723ccee2.c
  [11/14] clang target/main/other-f4be0e34.c
  [12/14] clang target/main/other-f4be0e34.functors.c
  [13/14] clang target/main/runtime.c
  [14/14] link target/main/main
  $ build
  ninja: no work to do.
  $ ./target/main/main

A comment in the file of the functor moves its lines. So the second files are
compiled again, and nothing else is:

  $ { echo '// A comment.'; cat coll.clm; } > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/8] clamc coll.clm
  [3/7] clamc other.clm
  [4/6] clang target/main/main-3c4f3b90.functors.c
  [5/6] clang target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main

So it is after a change to the body:

  $ sed 's/== 0/!= 0/' coll.clm > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/8] clamc coll.clm
  [3/7] clamc other.clm
  [4/6] clang target/main/main-3c4f3b90.functors.c
  [5/6] clang target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main
  $ ./target/main/main
  [1]

A change to a function of the argument has nothing to do with them:

  $ sed 's/a - b/b - a/' int_ord.clm > new && mv new int_ord.clm
  $ build
  [1/9] clamc main.clm
  [2/7] clamc int_ord.clm
  [3/7] clamc other.clm
  [4/5] clang target/main/int_ord-723ccee2.c
  [5/5] link target/main/main

Without `-o` the files are printed one after the other, and with it the second is
beside the first:

  $ clamc main.clm | grep '^// main'
  // main.c
  // main.functors.c
  $ clamc main.clm -o out.c && ls out*
  out.c
  out.functors.c

There is no second file for a module that applies nothing any more:

  $ cat > main.clm <<EOF
  > module other = #include "other";
  > int main() { return other::five(5) ? 0 : 1; }
  > EOF
  $ build
  [1/3] clamc main.clm
  [2/3] clang target/main/main-3c4f3b90.c
  [3/3] link target/main/main
  $ ./target/main/main
  [1]

A warning about the C of a body is found where the functor is applied, and shown
once, also if several modules apply it:

  $ cat > coll.clm <<EOF
  > module type Step { int step(); }
  > module same(by : Step) {
  >     bool is_same(int n) { return n == n; }
  > }
  > EOF
  $ echo 'int step() { return 1; }' > one.clm
  $ cat > other.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module own = coll::same(one);
  > bool five(int n) { return own::is_same(n); }
  > EOF
  $ cat > main.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module other = #include "other";
  > module a = coll::same(one);
  > module b = coll::same(one);
  > int main() { return a::is_same(1) && other::five(5) ? 0 : 1; }
  > EOF
  $ clam build main.clm
  warning: comparison always has the same result
      ┌─ coll.clm:3:34
    3 │      bool is_same(int n) { return n == n; }
      │                                   ^^^^^^ 
  $ clam check main.clm
  warning: comparison always has the same result
      ┌─ coll.clm:3:34
    3 │      bool is_same(int n) { return n == n; }
      │                                   ^^^^^^ 

A functor that a `.clmi` declares has its body in the `.clm`, which is then one
of the files that a module with an application is made of:

  $ cat > coll.clmi <<EOF
  > module type Step { int step(); }
  > module type TwiceOf { type Kept; int twice(); }
  > module twice(by : Step) : TwiceOf;
  > EOF
  $ cat > coll.clm <<EOF
  > module twice(by : Step) {
  >     type Kept = struct { int n; };
  >     int twice() { return by::step() * 2; }
  > }
  > int unused() { return 1; }
  > EOF
  $ cat > other.clmi <<EOF
  > int four();
  > EOF
  $ cat > other.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module own = coll::twice(one);
  > int four() { return own::twice() * 2; }
  > EOF
  $ cat > main.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module other = #include "other";
  > module a = coll::twice(one);
  > int main() { return a::twice() + other::four() - 6; }
  > EOF
  $ clam build main.clm && ./target/main/main
  $ build
  ninja: no work to do.
  $ clamc main.clm -o main.c --depfile=main.d && cat main.d
  main.c: \
    main.clm \
    coll.clmi \
    one.clm \
    other.clmi \
    coll.clm

A change to the body only changes the second files:

  $ sed 's/\* 2/* 3/' coll.clm > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/8] clamc coll.clm
  [3/7] clamc other.clm
  [4/6] clang target/main/main-3c4f3b90.functors.c
  [5/6] clang target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main
  $ ./target/main/main
  [3]

A module that includes it and applies nothing is not made of the `.clm`:

  $ cat > main.clm <<EOF
  > module coll = #include "coll";
  > module other = #include "other";
  > int main() { return other::four() - 6; }
  > EOF
  $ clam build main.clm && ./target/main/main
  $ sed 's/\* 3/* 2/' coll.clm > new && mv new coll.clm
  $ build
  [1/6] clamc coll.clm
  [2/5] clamc other.clm
  [3/4] clang target/main/other-f4be0e34.functors.c
  [4/4] link target/main/main

The C of a module has the layout of a hidden type that it uses. Here `main.c`
has a pointer to a `Kept`, and `other.c` does not:

  $ cat > coll.clmi <<EOF
  > module type Step { int step(); }
  > module type TwiceOf { type Kept; Kept* kept(); int twice(Kept* k); }
  > module twice(by : Step) : TwiceOf;
  > EOF
  $ cat > coll.clm <<EOF
  > int calls = 0;
  > module twice(by : Step) {
  >     type Kept = struct { int n; };
  >     Kept only = {};
  >     Kept* kept() { return &only; }
  >     int twice(Kept* k) { calls++; k.n = by::step() * 2; return k.n; }
  > }
  > int unused() { return 1; }
  > EOF
  $ cat > other.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module own = coll::twice(one);
  > int four() { return 4; }
  > EOF
  $ cat > main.clm <<EOF
  > module coll = #include "coll";
  > module one = #include "one";
  > module other = #include "other";
  > module a = coll::twice(one);
  > int main() { return a::twice(a::kept()) + other::four() - 6; }
  > EOF
  $ clam build main.clm && ./target/main/main

A function beside the functor is not a part of any application:

  $ sed 's/return 1/return 2/' coll.clm > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/7] clamc coll.clm
  [3/7] clamc other.clm
  [4/5] clang target/main/coll-e11a2501.c
  [5/5] link target/main/main

A member that is added to `Kept` changes the C of whoever uses it:

  $ sed 's/{ int n; }/{ long more; int n; }/' coll.clm > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/8] clamc coll.clm
  [3/7] clamc other.clm
  [4/6] clang target/main/main-3c4f3b90.functors.c
  [5/6] clang target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main
  $ ./target/main/main

A declaration that is added to the interface makes each user read it again, and
changes no C but that of `coll.clm`:

  $ echo 'int added();' >> coll.clmi
  $ echo 'int added() { return 3; }' >> coll.clm
  $ build
  [1/9] clamc main.clm
  [2/7] clamc coll.clm
  [3/7] clamc other.clm
  [4/5] clang target/main/coll-e11a2501.c
  [5/5] link target/main/main
  $ ./target/main/main
