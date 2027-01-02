What a build compiles again after a change.

  $ cat > limit.h <<EOF
  > #define LIMIT 3
  > static int extra(void) { return 0; }
  > EOF
  $ cat > shape.clmi <<EOF
  > type Size = struct { int width; struct { int value; } height; };
  > int area(int n);
  > EOF
  $ cat > shape.clm <<EOF
  > int area(int n) { return n * n; }
  > EOF
  $ cat > open.clm <<EOF
  > int twice(int n) { return n + n; }
  > EOF
  $ cat > main.clm <<EOF
  > module shape = #include "shape";
  > module open = #include "open";
  > module limit = #include "limit.h";
  > int main() { return shape::area(limit::LIMIT) + open::twice(1) + limit::extra(); }
  > EOF
  $ build() { clam build -v -j1 main.clm 2>&1 | grep -v Entering; }

Everything, and then nothing:

  $ build
  [1/10] clamc main.clm
  [2/10] clamc shape.clm
  [3/10] clamc open.clm
  [4/10] clamc --runtime-header
  [5/10] clamc --runtime
  [6/10] clang target/main/main-3c4f3b90.c
  [7/10] clang target/main/shape-f514f34f.c
  [8/10] clang target/main/open-b63d2f69.c
  [9/10] clang target/main/runtime.c
  [10/10] link target/main/main
  $ build
  ninja: no work to do.
  $ ./target/main/main
  [11]

A body, in a module with an interface and in one without:

  $ echo 'int area(int n) { return n; }' > shape.clm
  $ build
  [1/3] clamc shape.clm
  [2/3] clang target/main/shape-f514f34f.c
  [3/3] link target/main/main
  $ echo 'int twice(int n) { return 2 * n; }' > open.clm
  $ build
  [1/5] clamc main.clm
  [2/4] clamc open.clm
  [3/4] clang target/main/open-b63d2f69.c
  [4/4] link target/main/main
  $ ./target/main/main
  [5]

A comment, which changes no C:

  $ echo '// A comment.' >> open.clm
  $ build
  [1/5] clamc main.clm
  [2/4] clamc open.clm

One above a struct in an interface, which changes no C either:

  $ { echo '// A comment.'; cat shape.clmi; } > new.clmi && mv new.clmi shape.clmi
  $ build
  [1/5] clamc main.clm
  [2/4] clamc shape.clm

An interface:

  $ echo 'int other();' >> shape.clmi
  $ echo 'int other() { return 0; }' >> shape.clm
  $ build
  [1/5] clamc main.clm
  [2/4] clamc shape.clm
  [3/4] clang target/main/shape-f514f34f.c
  [4/4] link target/main/main

A struct in an interface that nothing uses, which changes no C:

  $ echo 'type Unused = struct { int width; };' >> shape.clmi
  $ build
  [1/5] clamc main.clm
  [2/4] clamc shape.clm

A C header: a macro, and then a function's body, which is not in the C of ours
that includes it:

  $ sed 's/LIMIT 3/LIMIT 4/' limit.h > new.h && mv new.h limit.h
  $ build
  [1/3] clamc main.clm
  [2/3] clang target/main/main-3c4f3b90.c
  [3/3] link target/main/main
  $ ./target/main/main
  [6]
  $ sed 's/return 0/return 100/' limit.h > new.h && mv new.h limit.h
  $ build
  [1/3] clamc main.clm
  [2/3] clang target/main/main-3c4f3b90.c
  [3/3] link target/main/main
  $ ./target/main/main
  [106]
  $ build
  ninja: no work to do.

The header that all of the C includes, when it is gone and when it has changed:

  $ rm target/main/clam.h
  $ build
  [1/6] clamc --runtime-header
  [2/6] clang target/main/main-3c4f3b90.c
  [3/6] clang target/main/shape-f514f34f.c
  [4/6] clang target/main/open-b63d2f69.c
  [5/6] clang target/main/runtime.c
  [6/6] link target/main/main
  $ echo '// Another.' >> target/main/clam.h
  $ build
  [1/5] clang target/main/main-3c4f3b90.c
  [2/5] clang target/main/shape-f514f34f.c
  [3/5] clang target/main/open-b63d2f69.c
  [4/5] clang target/main/runtime.c
  [5/5] link target/main/main
  $ build
  ninja: no work to do.

An interface that is new, and one that is gone:

  $ echo 'int twice(int n);' > open.clmi
  $ build
  [1/5] clamc main.clm
  [2/4] clamc open.clm
  $ rm open.clmi
  $ build
  [1/5] clamc main.clm
  [2/4] clamc open.clm

An option:

  $ clam build -v -j1 -DUNUSED main.clm
  [1/7] clamc main.clm
  [2/7] clamc shape.clm
  [3/6] clamc open.clm
  [4/5] clang target/main/main-3c4f3b90.c
  [5/5] link target/main/main

An error does not stop the others, and is reported once:

  $ echo 'type Bad = missing; int twice(int n) { return n; }' > open.clm
  $ echo 'int area(int n) { return unknown; } int other() { return 0; }' > shape.clm
  $ clam build -j1 main.clm
  error: cannot find `unknown` in this scope
      ┌─ shape.clm:1:26
    1 │  int area(int n) { return unknown; } int other() { return 0; }
      │                           ^^^^^^^ not found in this scope
  error: cannot find `missing` in this scope
      ┌─ open.clm:1:12
    1 │  type Bad = missing; int twice(int n) { return n; }
      │             ^^^^^^^ not found in this scope
  [2]

A module that is no longer included is not compiled:

  $ echo 'int main() { return 0; }' > main.clm
  $ build
  [1/3] clamc main.clm
  [2/3] clang target/main/main-3c4f3b90.c
  [3/3] link target/main/main

A build of a file can go on from another directory:

  $ mkdir -p project/lib one two/deep && echo 'int f() { return 1; }' > project/lib/m.clm
  $ echo 'module m = #include "lib/m"; int main() { return m::f() - 1; }' > project/main.clm
  $ project=$PWD/project
  $ (cd one && clam run "$project/main.clm" --build-dir "$project/out")
  $ echo 'module m = #include "lib/m"; int main() { return 1 - m::f(); }' > project/main.clm
  $ (cd two/deep && clam run "$project/main.clm" --build-dir "$project/out")

The C of a file has the real type behind an abstract one, so `clamc` runs again for
`user` and `main` when `lib.clm` changes. They have only pointers to `Total`, so
their C has only the name of the struct. `clang` does not run for them, neither when
a function changes nor when the struct has another member:

  $ mkdir hidden && cd hidden
  $ cat > lib.clmi <<EOF
  > type Total;
  > module type Any { type Key; }
  > module f(elem : Any) : { int get(); };
  > module s : { type Pair = struct { Total* total; }; };
  > Total* total();
  > int read(Total* total);
  > EOF
  $ cat > lib.clm <<EOF
  > type Total = struct { int n; };
  > module f(elem : Any) { int get() { return 1; } }
  > module s = #include "s";
  > Total kept = { 5 };
  > Total* total() { return &kept; }
  > int read(Total* total) { return total.n; }
  > EOF
  $ cat > s.clm <<EOF
  > module lib = #include "lib";
  > type Pair = struct { lib::Total* total; };
  > EOF
  $ cat > user.clmi <<EOF
  > module lib = #include "lib";
  > type Holder = struct { lib::Total* total; };
  > Holder hold();
  > EOF
  $ echo 'Holder hold() { return { lib::total() }; }' > user.clm
  $ cat > main.clm <<EOF
  > module lib = #include "lib";
  > module user = #include "user";
  > int main() { return lib::read(user::hold().total) - 5; }
  > EOF
  $ build >/dev/null
  $ sed 's/return 1;/return 2;/' lib.clm > new && mv new lib.clm
  $ build
  [1/7] clamc main.clm
  [2/6] clamc lib.clm
  [3/5] clamc user.clm
  $ sed 's/{ int n; }/{ int n; int more; }/; s/{ 5 }/{ 5, 0 }/' lib.clm > new && mv new lib.clm
  $ build
  [1/7] clamc main.clm
  [2/6] clamc lib.clm
  [3/6] clamc user.clm
  [4/5] clang target/main/lib-831a67ba.c
  [5/5] link target/main/main
  $ ./target/main/main
  $ clamc user.clm -o user.c && grep -c 'Total;' user.c && grep -c 'Total {' user.c
  1
  0
  [1]
  $ sed 's/type Total = .*/type Total = int;/; s/{ 5, 0 }/5/; s/total.n/*total/' lib.clm > new && mv new lib.clm
  $ build
  [1/7] clamc main.clm
  [2/7] clamc lib.clm
  [3/7] clamc user.clm
  [4/7] clang target/main/main-3c4f3b90.c
  [5/7] clang target/main/lib-831a67ba.c
  [6/7] clang target/main/user-d1075bab.c
  [7/7] link target/main/main
  $ ./target/main/main
  $ mv lib.clm away && clamc user.clm -o user.c
  error: cannot find `lib.clm`
      = in user.clm
      = note: `lib.clmi` declares the type `Total`, and only `lib.clm` says what it is
  [2]
  $ mv away lib.clm

A file that uses nothing with such a type does not read `lib.clm`:

  $ cat > other.clm <<EOF
  > module lib = #include "lib";
  > type Handle = lib::Total*;
  > int one() { return 1; }
  > EOF
  $ echo 'module other = #include "other"; int main() { return other::one() - 1; }' > main.clm
  $ build >/dev/null
  $ echo 'int more() { return 1; }' >> lib.clm
  $ build
  [1/3] clamc lib.clm
  [2/3] clang target/main/lib-831a67ba.c
  [3/3] link target/main/main
  $ cd ..
