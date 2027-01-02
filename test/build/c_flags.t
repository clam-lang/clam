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
