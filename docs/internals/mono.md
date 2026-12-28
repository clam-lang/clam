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

## Nothing gives it anything to do yet

The phase is there, and the driver runs it on every module. But an ascription is not implemented:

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
error: module types are not implemented yet
    ┌─ main.clm:6:1
  6 │  module s : Shape = shape;
    │  ^^^^^^^^^^^^^^^^^^^^^^^^^ 
```

So the table is empty for every program, and `Mono` gives back the Core that it got. What is missing is in `Modules`, which has to make the module `s`, and in `Interface`, which has to match `s` with `shape` and note what each thing in it is.

The Core below is what `Mono.run` really gives, for a table that was made by hand. In the program for it, `s` and `t` are files with the contents of `Shape`, and not ascriptions.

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
type s::Point@13 = struct { int; int; };
type shape::Point@13 = struct { int; int; };
type t::Point@13 = struct { int; int; };

import int s::sum#1(s::Point@13*);
import int shape::sum#1(shape::Point@13*);
import int t::sum#1(t::Point@13*);

int main() {
  shape::Point@13 p;
  p = (shape::Point@13){1, 2};
  s::Point@13 q;
  q = (s::Point@13){3, 4};
  t::Point@13 r;
  r = (t::Point@13){5, 6};
  shape::Point@13* %3 = &p;
  int %4 = shape::sum#1(%3);
  s::Point@13* %5 = &q;
  int %6 = s::sum#1(%5);
  int %7 = %4 + %6;
  t::Point@13* %8 = &r;
  int %9 = t::sum#1(%8);
  int %10 = %7 + %9;
  return %10;
}
```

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

The table must not lead back to where it started, or `Mono` would not end. The path of a module sees only what is above it ([modules.md](modules.md)), so no module can be made from itself.

## Two modules made from one share its struct and its function

Two types become one, so there is less in the Core after `Mono` than before:

- The structs `s::Point` and `t::Point` are left out. `shape::Point` is there already, as a module has every struct that it sees.
- Three imports become three times the one of `shape::sum`, and only the first is kept.

## What a name stands for can be C's

A module type has `int puts(const char* text);`, and the module that `s` is made from can have it from `<stdio.h>`, from an `extern` declaration, or written in Clam. `Lower` can't tell which. So it uses every function and variable of an ascribed module as one of Clam's (`State.global_of`), also if the module type says `extern`.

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

There is no import any more, as the header declares it. The header is added to those that the C has to include. If `s::puts` is an `extern` one, the import stays, with C's name:

```
import int extern::puts(const char*);

int main() {
  int %0 = extern::puts(c"hi");
  return %0;
}
```

## Deciding and replacing are two modules

`Mono` says what each type, struct and function really is, and looks at no statement. `Core_map` goes through the Core and rebuilds it with other types, structs and globals in it. The two meet in a `mapper`, which is three functions:

```
              what is s::Point?      body
              what is s::Item?       abstract
 Core_map  ------------------------------------>  Mono, with the table
           <------------------------------------
              shape::Point, int
```

- A local has its type with it in every place that uses it, and all of these are replaced alike.
- What `abstract` returns is not gone through again. So `Mono` does it itself, for an `Item` that is a pointer to another `Item`.
- What a module defines keeps its own name. Only what is in it changes.

## `Core_check` runs before it and after it

With `-fverify-intermediate-code`, the types in the Core are compared twice. If one use of `s::Point` was missed, the second time would find a `shape::Point` where an `s::Point` is asked for. With one check at the end, nobody would know which of the two phases made a mistake.

`clamc --emit-core` prints the Core after `Mono`.

## Where to look

1. [mono.mli](../../lib/mono/mono.mli), for the table and what comes out.
2. `run` in `lib/mono/mono.ml`, and `resolved` there, which follows a name.
3. [core_map.mli](../../lib/core_map/core_map.mli), for what is asked about each part of Core.
4. `realized` in `lib/interface/interface_intf.ml`, and `Lower.realized` in `lib/lower/lower.ml`, for where the table comes from.
5. `generate` in `lib/driver/driver.ml`, which runs `Lower`, `Mono` and the checks.
