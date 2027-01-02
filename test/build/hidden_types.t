What a build compiles again when a type changes that a `.clmi` hides. `main` passes
a pointer to `lib::T` on, which has a pointer to `low::V` in it.

  $ cat > low.clmi <<EOF
  > type V;
  > V* get();
  > int read(V* v);
  > EOF
  $ cat > low.clm <<EOF
  > type V = int;
  > V kept = 7;
  > V* get() { return &kept; }
  > int read(V* v) { return *v; }
  > EOF
  $ cat > lib.clmi <<EOF
  > type T;
  > T* get();
  > int read(T* t);
  > EOF
  $ cat > lib.clm <<EOF
  > module low = #include "low";
  > type T = struct { low::V*? at; };
  > T kept = { nullptr };
  > T* get() {
  >     kept.at = low::get();
  >     return &kept;
  > }
  > int read(T* t) { return low::read(t.at!); }
  > EOF
  $ cat > main.clm <<EOF
  > module lib = #include "lib";
  > int main() {
  >     int(lib::T*)* read = lib::read;
  >     return read(lib::get());
  > }
  > EOF
  $ build() { clam build -v -j1 main.clm 2>&1 | grep -v Entering; }
  $ build > /dev/null; ./target/main/main
  [7]

A comment in `low.clm`. `lib` needs to know what a `low::V` is, and `main` only that a
`lib::T` is a struct:

  $ echo '// A comment.' >> low.clm
  $ build
  [1/5] clamc lib.clm
  [2/4] clamc low.clm

Another type in `low.clm`, which changes the C of `lib` too:

  $ sed -i.old 's/type V = int;/type V = long;/; s/return \*v/return (int)*v/' low.clm
  $ build
  [1/5] clamc lib.clm
  [2/5] clamc low.clm
  [3/5] clang target/main/lib-831a67ba.c
  [4/5] clang target/main/low-0127f9ac.c
  [5/5] link target/main/main
  $ ./target/main/main
  [7]

Another member in the struct of `lib.clm`. The C of `main` has its name and stays as
it is:

  $ sed -i.old 's/at; }/at; int more; }/; s/{ nullptr }/{ nullptr, 1 }/' lib.clm
  $ build
  [1/5] clamc main.clm
  [2/4] clamc lib.clm
  [3/4] clang target/main/lib-831a67ba.c
  [4/4] link target/main/main
  $ ./target/main/main
  [7]

A pointer in place of the struct. Now `main` has to know what a `low::V` is:

  $ cat > lib.clm <<EOF
  > module low = #include "low";
  > type T = low::V*?;
  > T kept = nullptr;
  > T* get() {
  >     kept = low::get();
  >     return &kept;
  > }
  > int read(T* t) { return low::read((*t)!); }
  > EOF
  $ build
  [1/5] clamc main.clm
  [2/5] clamc lib.clm
  [3/5] clang target/main/main-3c4f3b90.c
  [4/5] clang target/main/lib-831a67ba.c
  [5/5] link target/main/main
  $ echo '// Another comment.' >> low.clm
  $ build
  [1/7] clamc main.clm
  [2/6] clamc lib.clm
  [3/5] clamc low.clm
  $ ./target/main/main
  [7]

Without the `.clm`, and with a mistake in it:

  $ mv low.clm low.old
  $ build
  clam: cannot find `low.clm` to compile for `low.clmi`
  $ echo 'type V = Missing; V kept; V* get() { return &kept; } int read(V* v) { return 1; }' > low.clm
  $ clam build main.clm
  error: cannot find `Missing` in this scope
      ┌─ low.clm:1:10
    1 │  type V = Missing; V kept; V* get() { return &kept; } int read(V* v) { return 1; }
      │           ^^^^^^^ not found in this scope
  error: module-level variable without an initializer
      ┌─ low.clm:1:21
    1 │  type V = Missing; V kept; V* get() { return &kept; } int read(V* v) { return 1; }
      │                      ^^^^ missing an initializer
  [2]
  $ mv low.old low.clm
  $ build
  [1/7] clamc main.clm
  [2/6] clamc lib.clm
  [3/5] clamc low.clm
  $ ./target/main/main
  [7]

A struct of a header in place of the `long`. As `T` is a pointer to a `V`, the C of all
three includes `h.h` now:

  $ cat > h.h <<EOF
  > #pragma once
  > typedef struct { int n; } Size;
  > EOF
  $ cat > low.clm <<EOF
  > module h = #include "h.h";
  > type V = h::Size;
  > V kept = { 7 };
  > V* get() { return &kept; }
  > int read(V* v) { return (int)v.n; }
  > EOF
  $ build
  [1/7] clamc main.clm
  [2/7] clamc lib.clm
  [3/7] clamc low.clm
  [4/7] clang target/main/main-3c4f3b90.c
  [5/7] clang target/main/lib-831a67ba.c
  [6/7] clang target/main/low-0127f9ac.c
  [7/7] link target/main/main
  $ ./target/main/main
  [7]

A change in the header, which `main` does not include itself:

  $ sed -i.old 's/int n/long before; long n/' h.h
  $ sed -i.old 's/{ 7 }/{ 1, 7 }/' low.clm
  $ build
  [1/7] clamc main.clm
  [2/7] clamc lib.clm
  [3/7] clamc low.clm
  [4/7] clang target/main/main-3c4f3b90.c
  [5/7] clang target/main/lib-831a67ba.c
  [6/7] clang target/main/low-0127f9ac.c
  [7/7] link target/main/main
  $ ./target/main/main
  [7]

An `int` again. No C includes the header, so a change in it compiles nothing:

  $ sed -i.old 's/h::Size/int/; s/{ 1, 7 }/7/; s/(int)v.n/*v/; /include/d' low.clm
  $ build
  [1/7] clamc main.clm
  [2/7] clamc lib.clm
  [3/7] clamc low.clm
  [4/7] clang target/main/main-3c4f3b90.c
  [5/7] clang target/main/lib-831a67ba.c
  [6/7] clang target/main/low-0127f9ac.c
  [7/7] link target/main/main
  $ ./target/main/main
  [7]
  $ echo '// A comment.' >> h.h
  $ build
  ninja: no work to do.
