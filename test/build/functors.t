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
  [7/14] cc target/main/main-3c4f3b90.c
  [8/14] cc target/main/main-3c4f3b90.functors.c
  [9/14] cc target/main/coll-e11a2501.c
  [10/14] cc target/main/int_ord-723ccee2.c
  [11/14] cc target/main/other-f4be0e34.c
  [12/14] cc target/main/other-f4be0e34.functors.c
  [13/14] cc target/main/runtime.c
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
  [4/6] cc target/main/main-3c4f3b90.functors.c
  [5/6] cc target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main

So it is after a change to the body:

  $ sed 's/== 0/!= 0/' coll.clm > new && mv new coll.clm
  $ build
  [1/9] clamc main.clm
  [2/8] clamc coll.clm
  [3/7] clamc other.clm
  [4/6] cc target/main/main-3c4f3b90.functors.c
  [5/6] cc target/main/other-f4be0e34.functors.c
  [6/6] link target/main/main
  $ ./target/main/main
  [1]

A change to a function of the argument has nothing to do with them:

  $ sed 's/a - b/b - a/' int_ord.clm > new && mv new int_ord.clm
  $ build
  [1/9] clamc main.clm
  [2/7] clamc int_ord.clm
  [3/7] clamc other.clm
  [4/5] cc target/main/int_ord-723ccee2.c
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
  [2/3] cc target/main/main-3c4f3b90.c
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
