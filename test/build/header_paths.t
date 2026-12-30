Each file here writes the path of one C header in another way, also through a link
to it and through a link to its directory.

  $ mkdir -p app/inc app/ui
  $ cat > app/inc/item.h <<EOF
  > typedef struct { int value; } Item;
  > struct tagged { int tag; };
  > static int counter = 5;
  > extern int shared;
  > static inline int get(Item *item) { return item->value; }
  > EOF
  $ ln -s ../inc/item.h app/ui/link.h
  $ ln -s ../inc app/ui/directory
  $ cat > app/holds.clm <<EOF
  > module type HasItem { type Item; }
  > module holds(elem : HasItem) {
  >     type Held = struct { elem::Item item; };
  >     int count = 0;
  >     int next() {
  >         count++;
  >         return count;
  >     }
  > }
  > EOF
  $ cat > app/ui/page.clm <<EOF
  > module functors = #include "../holds";
  > module item = #include "link.h";
  > module held = functors::holds(item);
  > int read(held::Held* held) { return item::get(&held.item) + item::counter; }
  > item::Item make(int value) { return (item::Item){ value }; }
  > EOF
  $ cat > app/side.clm <<EOF
  > module functors = #include "holds";
  > module item = #include "ui/directory/item.h";
  > module held = functors::holds(item);
  > int read(held::Held* held) { return item::get(&held.item) * 2; }
  > struct item::tagged tag(int tag) { return (struct item::tagged){ tag }; }
  > EOF

They are one header, so the types that are made of it are the same. Each C file
still has its own `counter`.

  $ cat > app/main.clm <<EOF
  > module c = #include "<stdio.h>";
  > module functors = #include "holds";
  > module page = #include "ui/page";
  > module side = #include "side";
  > module item = #include "inc/item.h";
  > module again = #include "./ui/../inc/item.h";
  > module link = #include "ui/link.h";
  > module held = functors::holds(item);
  > module held2 = functors::holds(again);
  > int shared = 3;
  > int main() {
  >     held::Held held = { page::make(7) };
  >     held2::Held* same = &held;
  >     struct link::tagged tagged = side::tag(4);
  >     item::counter++;
  >     c::printf(c"%d %d\n", page::read(same), side::read(same));
  >     c::printf(c"%d %d\n", again::counter, link::counter);
  >     c::printf(c"%d %d\n", tagged.tag, link::get(&held.item));
  >     c::printf(c"%d %d\n", held::next(), held2::next());
  >     return 0;
  > }
  > EOF
  $ (cd app && clam run main.clm)
  12 14
  6 6
  4 7
  1 1

The C of a module includes the header by the path that the module itself wrote, or
the first of them. `page` is read before the include of the header here.

  $ cat > app/reader.clm <<EOF
  > module page = #include "ui/page";
  > module item = #include "inc/item.h";
  > int main() {
  >     item::Item item = page::make(7);
  >     item::shared = 4;
  >     return item::get(&item) == 7 ? 0 : 1;
  > }
  > EOF
  $ included() { grep '^#include "/' "$1" | sed "s,$PWD/,,"; }
  $ (cd app && clamc reader.clm -o ../reader.c)
  $ included reader.c
  #include "app/inc/item.h"
  $ (cd app && clamc main.clm -o ../main.c)
  $ included main.c
  #include "app/inc/item.h"

A header outside of the project is one file too, if one module finds it beside
itself and another with `-I`.

  $ mkdir -p outside/lib outside/app/ui
  $ cp app/inc/item.h outside/lib
  $ cp app/holds.clm outside/app
  $ cat > outside/app/ui/page.clm <<EOF
  > module functors = #include "../holds";
  > module item = #include "<item.h>";
  > module held = functors::holds(item);
  > int read(held::Held* held) { return item::get(&held.item); }
  > EOF
  $ cat > outside/app/main.clm <<EOF
  > module functors = #include "holds";
  > module page = #include "ui/page";
  > module item = #include "../lib/item.h";
  > module held = functors::holds(item);
  > int main() {
  >     held::Held held = { { 7 } };
  >     return page::read(&held) == 7 ? 0 : 1;
  > }
  > EOF
  $ (cd outside/app && clam run -I ../lib main.clm)
