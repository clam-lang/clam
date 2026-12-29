# Mono

A module can be given a module type, as in `module s : Shape = shape;`. This is called an ascription. After it, `s` has types, functions and variables of its own for every phase up to `Lower`. `Mono` turns the Core of a module into Core that has only those of `shape`. So an ascription costs nothing when the program runs.

```
        Interface.t                        Typed.t
     what s::sum really is                    |
             |                            Lower.run
      Lower.realized                          |
             |                                v
             |  the table               Core, with s::sum
             +----------------+-----------------+
                              |
                           Mono.run
                              |
                              v
                      Core, with shape::sum
                              |
                          C_backend
```

## An ascription leaves nothing in the program

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point* p) {
    return p.x + p.y;
}
```

```c
// main.clm
module shape = #include "shape";
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}
module s : Shape = shape;

int main() {
    s::Point own = { 3, 4 };
    return s::sum(&own) - 7;
}
```

```
type Point = struct { int; int; };

import int sum(Point*);

int main() {
  Point own;
  own = (Point){3, 4};
  Point* %1 = &own;
  int %2 = sum(%1);
  int %3 = %2 - 7;
  return %3;
}
```

This is the Core of `main.clm` after `Mono`. The `Point` and the `sum` in it are those of `shape`, and it is the same Core as if `main` had used `shape` itself.

Code for functors and generic functions will be made in this phase too. It is the only one that may look at the implementation of another module, as it needs the body of a generic function.

## One program on its way through

Here `t` is made from `s`, and `s` from `shape`. `shape.clm` is the one above.

```c
module shape = #include "shape";
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}
module s : Shape = shape;
module t : Shape = s;

int main() {
    shape::Point p = { 1, 2 };
    s::Point q = { 3, 4 };
    t::Point r = { 5, 6 };
    return shape::sum(&p) + s::sum(&q) + t::sum(&r);
}
```

**1. The Core from `Lower`.** There are three structs and three functions, as for any three modules:

```
type main::Point@70 = struct { int; int; };
type main::Point@70 = struct { int; int; };
type shape::Point@13 = struct { int; int; };

import int main::sum#5(main::Point@70*);
import int main::sum#8(main::Point@70*);
import int shape::sum#1(shape::Point@13*);

int main() {
  shape::Point@13 p;
  p = (shape::Point@13){1, 2};
  main::Point@70 q;
  q = (main::Point@70){3, 4};
  main::Point@70 r;
  r = (main::Point@70){5, 6};
  shape::Point@13* %3 = &p;
  int %4 = shape::sum#1(%3);
  main::Point@70* %5 = &q;
  int %6 = main::sum#5(%5);
  int %7 = %4 + %6;
  main::Point@70* %8 = &r;
  int %9 = main::sum#8(%8);
  int %10 = %7 + %9;
  return %10;
}
```

The names in this text come from the file, and `s` and `t` are both in `main.clm`. So it does not show which is which: `sum#5` is `s::sum` and `sum#8` is `t::sum`. The `main::Point@70` of `q` is `s::Point`, and that of `r` is `t::Point`.

**2. The table.** It has one step for each thing that a module type gave a module:

```
 structs      t::Point ----> s::Point ----> shape::Point
 functions    t::sum   ----> s::sum   ----> shape::sum
```

**3. The way to the end.** `t::sum` is `s::sum`, which is in the table too. `Mono` follows it until it comes to a name that stands for nothing else, `shape::sum`.

**4. The Core after it.** Every use of the three is now one of `shape`. So the text needs no module and no number to tell them apart:

```
type Point = struct { int; int; };

import int sum(Point*);

int main() {
  Point p;
  p = (Point){1, 2};
  Point q;
  q = (Point){3, 4};
  Point r;
  r = (Point){5, 6};
  Point* %3 = &p;
  int %4 = sum(%3);
  Point* %5 = &q;
  int %6 = sum(%5);
  int %7 = %4 + %6;
  Point* %8 = &r;
  int %9 = sum(%8);
  int %10 = %7 + %9;
  return %10;
}
```

The statements are the same, one for one.

## `Check` must not know what a module is made from

`s::Point` and `shape::Point` are two types for the user, and `shape::sum(&q)` is an error ([DESIGN.md](../../DESIGN.md), "Each module that is given a signature has its own types"). If `Shape` had only `type Point;`, the size of `s::Point` would not be known either.

So the phases before this one see only what the module type says. The table goes past them, in the `Interface.t` (`realized`), and `Check` does not look at it. `Lower.realized` makes the table for `Mono` from it, with the types and names of Core.

| In the table | Example | What it stands for |
|---|---|---|
| `type_of` | an abstract type, `s::Item` | a type, as `int` |
| `body_of` | a struct, a union or an enum union, `s::Point` | another one, `shape::Point` |
| `global_of` | a function or a variable, `s::sum` | `shape::sum`, or something of C's |

The table can lead back to where it started only if a `.clmi` declares a module by its type, and that is an error (see below).

## Two modules made from one share its struct and its function

Two types become one, so there is less in the Core after `Mono` than before:

- The structs `s::Point` and `t::Point` are left out, as nothing uses them any more.
- Three imports become three times the one of `shape::sum`, and only the first is kept.

## Only the structs that are used stay

```c
// shape.clm
type Point = struct { int x; int y; };
type Cache = struct { long hits; };
int sum(Point p) {
    return p.x + p.y;
}
```

```c
// main.clm
module shape = #include "shape";

int main() {
    return shape::sum({ 1, 2 }) - 3;
}
```

`Lower` gives the Core of `main` every struct that `main` sees, so also `Cache`. `Mono` goes through what `main` declares and does, and keeps `Point`, with the structs that are inside it (`used_adts`).

If `Cache` stayed, then each change to it would change the C of `main`, and `cc` would compile `main` again for nothing ([build.md](build.md)).

## What a name stands for can be C's

A module type has `int puts(const char*? text);`, and the module that `s` is made from can have it from `<stdio.h>`, from an `extern` declaration, or written in Clam. `Lower` can't tell which. So it uses every function and variable of an ascribed module as one of Clam's (`State.global_of`), also if the module type says `extern`.

`Mono` finds out from the table. This is what it makes of

```
import int puts(const char*);

int main() {
  int %0 = puts(c"hi");
  return %0;
}
```

if `s::puts` is the one of the header:

```
int main() {
  int %0 = header::puts(c"hi");
  return %0;
}
```

The structs that the header declares are left out here. There is no import any more, as the header declares it. The header is added to those that the C has to include. If `s::puts` is an `extern` one, the import stays, with C's name:

```
import int extern::puts(const char*);

int main() {
  int %0 = extern::puts(c"hi");
  return %0;
}
```

## Only here is the `.clm` of another module read

```c
// lib.clmi
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}
module s : Shape;
```

```c
// lib.clm
module shape = #include "shape";
module s = shape;
```

```c
// main.clm
module lib = #include "lib";

int main() {
    lib::s::Point own = { 3, 4 };
    return lib::s::sum(&own) - 7;
}
```

`main` sees only `lib.clmi`, which does not say what `s` is. So `lib::s::sum` is not in the table, though its owner is a module. That makes `Lookup` ask for what `lib.clm` says, and add it to the table:

```
 lib::s::sum     not known, so lib.clm is read     shape::sum
 lib::s::Point   known now                         shape::Point
```

```
type Point = struct { int; int; };

import int sum(Point*);

int main() {
  Point own;
  own = (Point){3, 4};
  Point* %1 = &own;
  int %2 = sum(%1);
  int %3 = %2 - 7;
  return %3;
}
```

- It is the driver that reads the file (`realized_by_implementation`), and only the declarations in it, not the bodies of the functions. It does so once for each module, and not at all if no name leads there. The file is then one that `main` depends on ([build.md](build.md)).
- `main` had no `shape::Point` in its Core, as it does not see `shape`. The table has the members of every struct that was read (`adts`), and `Mono` takes from it what is used now.
- An error in the declarations of `lib.clm` is reported for `main` too, as `main` cannot be compiled without them.

### A module can be made from itself

A path in one file sees only what is above it. But two files can each name a module of the other. Say `a.clm` has `module s = b::t;`, and `b.clm` has `module t = a::s;`. Neither file is wrong alone, and only `Lookup` sees both. It keeps the names that led to where it is, and stops when it comes to one of them again:

```
error: module `a::s` is defined as itself
    = in a.clm
```

The modules of the file that is compiled are all followed first. So this is an error also if nothing uses them.

The types of modules can go round without the modules doing so, as when `a::s::Q` is a `b::t::Q*` and `b::t::Q` is `a::s::Q`. Then the error is about the type. In a circle of modules that only have types, it is about the type too, as `Lookup` can't tell the two apart.

If all of the circle can be seen from the file that is compiled, `Modules` has reported it before ([modules.md](modules.md)).

## Finding, deciding and replacing are three modules

`Lookup` follows a name through the table to what it really is. `Mono` decides what is left in the Core: which structs, imports and headers. Neither looks at a statement. `Core_map` goes through the Core and rebuilds it with other types, structs and globals in it. The two meet in a `mapper`, which is three functions:

```
              what is s::Point?      body
              what is s::Item?       abstract
 Core_map  ------------------------------------>  Lookup, with the table
           <------------------------------------
              shape::Point, int
```

- A local has its type with it in every place that uses it, and all of these are replaced alike.
- What `abstract` returns is not gone through again. So `Lookup` does it itself, for an `Item` that is a pointer to another `Item`.
- What a module defines keeps its own name. Only what is in it changes.

## `Core_check` runs before it and after it

With `-fverify-intermediate-code`, the types in the Core are compared twice. If one use of `s::Point` was missed, the second time would find a `shape::Point` where an `s::Point` is asked for. With one check at the end, nobody would know which of the two phases made a mistake.

`clamc --emit-core` prints the Core after `Mono`.

## Where to look

1. [mono.mli](../../lib/mono/mono.mli), for what goes in and what comes out, and `lib/mono/realized.ml` for the table.
2. `core` in `lib/mono/mono.ml`, and [lookup.mli](../../lib/mono/lookup.mli), which follows a name.
3. [core_map.mli](../../lib/core_map/core_map.mli), for what is asked about each part of Core.
4. `realized` in `lib/interface/interface_intf.ml`, and `Lower.realized` in `lib/lower/lower.ml`, for where the table comes from.
5. `generate` in `lib/driver/driver.ml`, which runs `Lower`, `Mono` and the checks.
