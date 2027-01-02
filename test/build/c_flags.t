`CFLAGS` is given to `clang` after the flags of `clam`, split at blanks, in the
rule that compiles and in the one that links:

  $ cat > main.clm <<EOF
  > int main() { return 0; }
  > EOF
  $ CFLAGS=' -DONE	-DTWO ' clam build main.clm
  $ grep -c "'-DONE' '-DTWO'" target/main/build.ninja
  2

A change to it compiles the program again, and the same `CFLAGS` do not:

  $ CFLAGS='-DONE -DTWO' clam build -v main.clm
  ninja: no work to do.
  $ env -u CFLAGS clam build -j1 -v main.clm
  [1/3] clang target/main/main-3c4f3b90.c
  [2/3] clang target/main/runtime.c
  [3/3] link target/main/main

A header can declare something else with it than what `clamc` has read. The C is
still checked against the header:

  $ cat > apply.h <<EOF
  > #ifdef WIDE
  > typedef long arg;
  > #else
  > typedef int arg;
  > #endif
  > typedef int visit(arg *at);
  > static inline int apply(visit *f) { arg n = 21; return f(&n); }
  > EOF
  $ cat > wide.clm <<EOF
  > module h = #include "apply.h";
  > 
  > int twice(int*? at) {
  >     return *at! * 2;
  > }
  > 
  > int main() {
  >     return h::apply(twice) - 42;
  > }
  > EOF
  $ clam run wide.clm
  $ CFLAGS=-DWIDE clam run wide.clm 2>&1 | grep -o 'error: .*'
  error: incompatible function pointer types passing 'int (*)(int *)' to parameter of type 'visit *' (aka 'int (*)(long *)') [-Wincompatible-function-pointer-types]
