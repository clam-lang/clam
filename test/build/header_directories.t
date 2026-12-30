`cc` says where it looks for C headers, in English whatever the language is:

  $ cat > main.clm <<END
  > module c = #include "<stdlib.h>";
  > int main() { return c::abs(0); }
  > END
  $ mkdir translated && cat > translated/cc <<END
  > #!/bin/sh
  > test "\$LC_ALL" = C || exec echo 'la recherche commence ici :' >&2
  > exec $(command -v cc) "\$@"
  > END
  $ chmod +x translated/cc
  $ env LC_ALL=fr_FR.UTF-8 PATH=$PWD/translated:$PATH clamc -fsyntax-only main.clm

If it fails, or does not say it, that is the error:

  $ mkdir broken && cat > broken/cc <<END
  > #!/bin/sh
  > echo 'cc: no developer tools were found' >&2
  > exit 1
  > END
  $ chmod +x broken/cc
  $ PATH=$PWD/broken:$PATH clamc -fsyntax-only main.clm
  clamc: `cc -E -v` failed:
  cc: no developer tools were found
  [2]
  $ mkdir silent && cat > silent/cc <<END
  > #!/bin/sh
  > echo 'a compiler' >&2
  > END
  $ chmod +x silent/cc
  $ PATH=$PWD/silent:$PATH clamc -fsyntax-only main.clm
  clamc: `cc -E -v` does not say where it looks for headers
  [2]

A module with no C headers does not need it, also if it applies a functor:

  $ cat > ints.clm <<END
  > type Key = int;
  > int compare(Key a, Key b) { return a - b; }
  > END
  $ cat > plain.clm <<END
  > module ints = #include "ints";
  > module type Ord {
  >     type Key;
  >     int compare(Key a, Key b);
  > }
  > module reversed(elem : Ord) {
  >     int compare(elem::Key a, elem::Key b) { return elem::compare(b, a); }
  > }
  > module down = reversed(ints);
  > int first() { return down::compare(1, 2); }
  > END
  $ PATH=$PWD/broken:$PATH clamc -o ints.c ints.clm
  $ PATH=$PWD/broken:$PATH clamc -o plain.c plain.clm
  $ PATH=$PWD/broken:$PATH clamc -fsyntax-only plain.clm

One that has them only through a functor of another module does:

  $ cat > magnitude.clm <<END
  > module c = #include "<stdlib.h>";
  > module type Num { int value(); }
  > module magnitude(n : Num) {
  >     int get() { return c::abs(n::value()); }
  > }
  > END
  $ cat > minus.clm <<END
  > int value() { return -3; }
  > END
  $ cat > applies.clm <<END
  > module magnitude = #include "magnitude";
  > module minus = #include "minus";
  > module three = magnitude::magnitude(minus);
  > int get() { return three::get(); }
  > END
  $ clamc -o applies.c applies.clm
  $ PATH=$PWD/broken:$PATH clamc -o applies.c applies.clm
  clamc: `cc -E -v` failed:
  cc: no developer tools were found
  [2]
