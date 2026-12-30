A C header is one file, however it is written. As an argument of a functor it is a
part of a name in the C, which is the same wherever the project is.

  $ mkdir -p one/app/inc one/app/ui one/lib vendor
  $ echo 'typedef struct { int value; } Item;' > one/app/inc/item.h
  $ cp one/app/inc/item.h one/lib/beside.h
  $ cp one/app/inc/item.h vendor/found.h
  $ cat > one/app/holds.clm <<EOF
  > module type HasItem { type Item; }
  > module holds(elem : HasItem) {
  >     type Held = struct { elem::Item* item; };
  > }
  > EOF
  $ cat > one/app/main.clm <<EOF
  > module functors = #include "holds";
  > module inside = #include "inc/item.h";
  > module beside = #include "../lib/beside.h";
  > module found = #include "found.h";
  > module a = functors::holds(inside);
  > module b = functors::holds(beside);
  > module c = functors::holds(found);
  > void f(a::Held* x, b::Held* y, c::Held* z) {}
  > int main() { return 0; }
  > EOF
  $ mkdir -p two/deep
  $ cp -R one/app one/lib two/deep
  $ vendor=$PWD/vendor
  $ names() { grep 'main_.*_f(.*;' "$1" | grep -o 'holds_[0-9a-f]*_Held'; }
  $ (cd one/app && clamc -I "$vendor" main.clm -o "$OLDPWD/one.c")
  $ names one.c | sort -u | wc -l | tr -d ' '
  3
  $ names one.c > here
  $ (cd two/deep/app && clamc -I "$vendor" main.clm -o "$OLDPWD/two.c")
  $ names two.c | diff here -
  $ clamc --project-root one/app -I "$vendor" one/app/main.clm -o above.c
  $ names above.c | diff here -

A symbolic link leads to the same header.

  $ ln -s ../inc/item.h one/app/ui/link.h
  $ cat > one/app/linked.clm <<EOF
  > module functors = #include "holds";
  > module item = #include "inc/item.h";
  > module link = #include "ui/link.h";
  > module a = functors::holds(item);
  > module b = functors::holds(link);
  > void f(a::Held* held) { b::Held* same = held; }
  > EOF
  $ (cd one/app && clamc -fsyntax-only linked.clm)

The quotes in a header look beside the path that it is found by. If the link has
other files beside it than the header has, that would be one header with two
meanings.

  $ echo 'typedef int Size;' > one/app/inc/size.h
  $ echo 'typedef long Size;' > one/app/ui/size.h
  $ echo '#include "size.h"' > one/app/inc/item.h
  $ cat > one/app/other.clm <<EOF
  > module item = #include "inc/item.h";
  > module link = #include "ui/link.h";
  > item::Size a = 1;
  > link::Size b = 2;
  > EOF
  $ (cd one/app && clamc -fsyntax-only other.clm 2>&1) | sed "s,$PWD/,,"
  error: failed to read C headers
      ┌─ other.clm:2:15
    2 │  module link = #include "ui/link.h";
      │                ^^^^^^^^^^^^^^^^^^^^ cannot be read as C
      = note: `inc/item.h` includes other files here than by the path of an earlier `#include`
