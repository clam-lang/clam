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

The code of functors is made in this phase too (see below), and that of generic functions will be. It is the only one that may look at the implementation of another module, as it needs their bodies.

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

import int s::sum(main::Point@70*);
import int t::sum(main::Point@70*);
import int sum(shape::Point@13*);

int main() {
  shape::Point@13 p;
  p = (shape::Point@13){1, 2};
  main::Point@70 q;
  q = (main::Point@70){3, 4};
  main::Point@70 r;
  r = (main::Point@70){5, 6};
  shape::Point@13* %3 = &p;
  int %4 = sum(%3);
  main::Point@70* %5 = &q;
  int %6 = s::sum(%5);
  int %7 = %4 + %6;
  main::Point@70* %8 = &r;
  int %9 = t::sum(%8);
  int %10 = %7 + %9;
  return %10;
}
```

A struct is named after the file, and `s` and `t` are both in `main.clm`. So the text does not show which is which: the `main::Point@70` of `q` is `s::Point`, and that of `r` is `t::Point`.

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
| `type_of` | an abstract type, `s::Item` or the `Item` of a `.clmi` | a type, as `int` |
| `body_of` | a struct, a union or an enum union, `s::Point` | another one, `shape::Point` |
| `global_of` | a function or a variable, `s::sum` | `shape::sum`, or something of C's |
| `argument_of` | a module that a `.clmi` only declares, as the argument of a functor | the module that its `.clm` defines it as |
| `applications` | `module a = cell(int_ord);` | what `elem` is, and which functions are made for `a` |
| `declare_functors` | `module cell(elem : Ord) : CellOf;` in a `.clmi` | nothing yet: only the `.clm` of that module says it |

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

`Lower` gives the Core of `main` every struct that `main` sees, so also `Cache`. `Mono` goes through what `main` declares and does, and keeps `Point`, with the structs that are inside it (`Aggregates.needed_in_core`).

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

- It is the driver that reads the file (`implementation_behind`), and only the declarations in it, not the bodies of the functions. It does so once for each module, and not at all if no name leads there. The file is then one that `main` depends on ([build.md](build.md)).
- `main` had no `shape::Point` in its Core, as it does not see `shape`. The table has the members of every struct that was read (`adts`), and `Mono` takes from it what is used now.
- An error in the declarations of `lib.clm` is reported for `main` too, as `main` cannot be compiled without them. `clam build` shows it once.

### An abstract type of a `.clmi` is found in the same way

```c
// lib.clmi
type Total;
Total* start();
int next(Total* t);
```

```c
// lib.clm
type Total = int;                  // only this file says it
Total kept = 1;

Total* start() {
    return &kept;
}

int next(Total* t) {
    return ++*t;
}
```

```c
// main.clm
module lib = #include "lib";

int main() {
    int(lib::Total*)* call = &lib::next;
    return call(lib::start()) - 2; // the call needs the type that `next` has in C
}
```

In the Core that `Lower` makes of `main`, `lib::Total` is an `Abstract`. `Lookup` asks for `lib.clm` when it comes to it, and what is left has no abstract type:

```
import int* start();
import int next(int*);
```

- That goes on through several files, if the `Total` of `lib.clm` is in turn an abstract type of another module.
- It stops at a struct. With `type Total = struct { low::V* next; };` in `lib.clm`, `main` passes only pointers to a `Total` on, and C needs no more than the name. So the Core has a `type Total = struct;` (`Core.declared`), and nobody asks what `low.clm` hides behind `V`. Otherwise the first of 400 files that each hide such a struct would read all 400.
- The C backend raises for an `Abstract`, so one that is left by mistake can't pass.
- Only what `main` uses is looked up. A `type Handle = lib::Total*;` that nothing uses does not read `lib.clm` (`Lookup.follow_all_of`), and then `main` does not depend on it.
- If there is no `lib.clm`, the error says that `lib.clm` can't be found, with a note that names `Total` (`Type_not_available`).
- `clamc -fsyntax-only` makes no C, so there a type that can't be found stays an `Abstract` (`Known_if`), and `main` is right or wrong by the interfaces alone. If `lib.clm` is there it is read, as only that can show that two hidden types are defined as each other.
- Two `extern` declarations of one C symbol can differ only now, when `Total` is known. `Mono` keeps both imports, and the driver reports them (`Externs.check_used`), with the types that `main` can see.

The alternative was a C struct for each abstract type, one that is never defined. Then two C files have different types for `next`, and to call it by the wrong one is undefined behaviour (`DESIGN.md`, "The C has the type behind an abstract one").

### A module can be made from itself

A path in one file sees only what is above it. But two files can each name a module of the other. Say `a.clm` has `module s = b::t;`, and `b.clm` has `module t = a::s;`. Neither file is wrong alone, and only `Lookup` sees both. It keeps the names that led to where it is, and stops when it comes to one of them again:

```
error: module `s` is defined as itself
    ┌─ a.clm:2:12
  2 │  module s = b::t;
    │             ^^^^ leads back to the module being defined
```

The error is at a definition in the circle, as for a type ([below](#a-type-that-is-defined-as-itself-is-reported-at-its-definition)).

If the module on the circle is inside another, the place is the line that defines the inner one, as far as this file has its braces (`Type_places.of_module_in_file`). Say `a.clmi` has `module s : sig::Outer;`, whose `inner` is on the circle:

```
error: module `s::inner` is defined as itself
    ┌─ a.clm:4:20
  4 │      module inner = b::t;
    │                     ^^^^ leads back to the module being defined
```

That is also the place if these braces are of `module outer { ... }`, and `s` is defined with `module s = outer;`. With `module s = b::u;` or the application of a functor, the place is what `s` is defined as.

The modules of the file that is compiled are all followed first. So this is an error also if nothing uses them.

The types of modules can go round without the modules doing so, as when `a::s::Q` is a `b::t::Q*` and `b::t::Q` is `a::s::Q`. Then the error is about the type. In a circle of modules that only have types, it is about the type too, as `Lookup` can't tell the two apart.

If all of the circle can be seen from the file that is compiled, `Modules` has reported it before ([modules.md](modules.md)).

### An argument of a functor can be such a module

A type that a functor makes is known by the functor and the arguments ([modules.md](modules.md)). With `module s = int_ord;` in `lib.clm`, the `Cell` of `cell(lib::s)` is that of `cell(int_ord)`, and `lib.clm` takes it for that. A file that sees only `lib.clmi` can't.

`main` below sees one function in two ways, and its type has to be the same in both:

```c
// lib.clmi
module coll = #include "coll";
module s : coll::Ord<Key = int>;
module u : {
    type C;
    C* get();
};
```

```c
// lib.clm
module int_ord = #include "int_ord";
module user = #include "user";
module s = int_ord;
module u = user;
```

| In `main` | What it stands for | What it returns, by who says so |
|---|---|---|
| `user::get` | itself | a `Cell` of `cell(lib::s)`, says `user.clm` |
| `lib::u::get` | `user::get` | a `Cell` of `cell(int_ord)`, says `lib.clm` |

So `Lookup` follows the arguments of an application too, with `argument_of` in the table, and both are of `cell(int_ord)` in the end. The whole program is `test/cases/run/functor_applied_to_declared`.

## The code of a functor is made for each application

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```

```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;

    bool holds(Cell* c, elem::Key k) {
        checks++;
        return elem::compare(c.key, k) == 0;
    }
}
```

```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::cell(int_ord);

int main() {
    a::Cell x = { 5 };
    return a::holds(&x, 5) - 1;
}
```

**1. The Core of `main`** calls `a::holds`, and has only an import for it:

```
import bool a::holds(Cell*, int);
```

**2. The Core of the body.** The driver has `coll.clm` checked, and `Lower.functors` makes Core of the body of `cell`, as of a module. `coll::Key` is the `elem::Key` of the source:

```
type Cell = struct { coll::Key; };

import int elem::compare(coll::Key, coll::Key);

int cell::checks = 0;

bool cell::holds(Cell* c, coll::Key k) {
  cell::checks = cell::checks + 1;
  int %2 = elem::compare(c->key, k);
  bool %3 = %2 == 0;
  return %3;
}
```

**3. The names of the application.** The table has an entry for `a` (`Realized.application`). It says what each name of `elem` is in `int_ord`, and which function of `main` is made for each one that `cell` shows. `Instance.make` puts these in the body:

| In the body | In `a` | From |
|---|---|---|
| `elem::Key` | `int` | `arguments` |
| `elem::compare` | `int_ord::compare` | `arguments` |
| `Cell` | the `Cell` of `cell(int_ord)` | the body defines it |
| `checks`, `holds` | `a::checks`, `a::holds` | `made` |

`int_ord` could be an ascribed module too, or one that only a `.clm` says. So `Lookup` follows what it has to the end, as for `main` itself:

```
type Cell = struct { int; };

import int compare(int, int);

int a::checks = 0;

bool a::holds(Cell* c, int k) {
  a::checks = a::checks + 1;
  int %2 = compare(c->key, k);
  bool %3 = %2 == 0;
  return %3;
}
```

- The code of all the applications in `main.clm` is put together (`Mono.together`), and becomes a second C file, `main.functors.c` ([build.md](build.md)). `clamc --emit-core` prints it after the Core of `main`.
- `Mono.run` asks for the body of a functor when it comes to an application of it (`body_of`). The driver then checks the file of the functor, and lowers that one body. It is lowered once, however many applications there are.
- A variable that has no name in the source, as the array of `char[] name = { 'a', 'b' };`, gets a symbol for each application, as `checks` below does.
- An application is code of the module that writes it, also if nothing uses it. Whoever uses `a::holds` through `main` has an import of it.
- `Core_check` looks at the Core of steps 2 and 3. In step 2 it is told that this is a `Functor_body`, in which an `elem::Key` is a value. The other is a `Module`, and there it is an error if anything of a parameter or of the body of a functor is left, also behind a pointer.

### A name of an application is followed through the body

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```

```c
// main.clm
module int_ord = #include "int_ord";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Key;
    type Cell;
    module order : Ord;
    bool holds(Cell* cell, Key key);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
    type Key = elem::Key;
    type Cell = struct { Key key; };
    module order = elem;
    int checks = 0;

    bool holds(Cell* cell, Key key) {
        checks++;
        return order::compare(cell.key, key) == 0;
    }
}

module a = cell(int_ord);

bool is_five(a::Cell* c) { return a::holds(c, 5); }
```

`a` has only what `CellOf` lists. In the program, `a::Cell` is a struct, and `a::order::compare` is a function of `int_ord`. No phase before this one knows that. The table has what `CellOf` is in `cell`, as for any ascription, and what `elem` is in `a`. `Lookup` puts the two together when a name of `a` is asked for:

| What is asked for | In `cell` | In the body | In the end |
|---|---|---|---|
| `a::holds` | the `holds` of `CellOf` | `holds`, which the body defines | `a::holds` itself |
| `a::order::compare` | `order::compare` of `CellOf` | `elem::compare` | `int_ord::compare` |
| `a::Cell`, abstract | the `Cell` of `CellOf` | a struct of the body | the struct, with `cell(int_ord)` |

- `Lookup.global_in_module` does the last two steps, and remembers each answer with the module that is made. For a type it is `types_in_application`.
- `checks` is not in `made`, as `CellOf` does not list it. `Instance.make` gives it a symbol of `main` that is known by two things: the `checks` of the body, and the module `a` (`Symbol.instantiate`). No other code can name it, as `a` does not show it.
- The Core of `main` gets the struct too, though nothing in `main.clm` can look into it. So both C files write the same type for `a::holds`.
- The other way is a table with an entry for each name of `a`. Whoever makes that has to read the body of `cell`, for each module that includes `main`, and most of them ask for a few names or none.

### An application in a body is made again for each one around it

```c
// int_key.clm
type Key = int;
```

```c
// main.clm
module type Any {
    type Key;
}

module counter(elem : Any) {
    int count = 0;

    void add(elem::Key* key) { count++; }
}

module two(elem : Any) {
    module left = counter(elem);
    module right = counter(elem);

    void add(elem::Key* key) {
        left::add(key);
        right::add(key);
    }
}

module int_key = #include "int_key";
module a = two(int_key);
```

`Interface` keeps the two applications in the body of `two` in the table, with `in_body_of = two`. Their argument is `elem`, so there is no code to make for them yet. That is made for `a`:

| | In `two` | In `a` |
|---|---|---|
| the application | `counter(elem)` | `counter(int_key)` |
| what `left::add` is | the `add` of `counter` | `a::left::add`, a function of its own |
| what `right::add` is | the `add` of `counter` | `a::right::add` |

`make_all` in `mono.ml` has a queue. It starts with the applications that are written at the top of the file. Each one that it makes puts those of its body at the front:

| Waiting | Made |
|---|---|
| `a` | |
| `a::left`, `a::right` | `a` |
| `a::right` | `a`, `a::left` |
| | `a`, `a::left`, `a::right` |

`main.functors.c` then has all three:

```
int a::left::count = 0;
int a::right::count = 0;

void a::add(int* key) {
  a::left::add(key);
  a::right::add(key);
}

void a::left::add(int* key) {
  a::left::count = a::left::count + 1;
}

void a::right::add(int* key) {
  a::right::count = a::right::count + 1;
}
```

- `Lookup.modules_in_body` says what `left` is in `a`: it takes the arguments of `counter(elem)`, and puts what `a` has for `elem` in them. The result is an application like one that is written, so everything after that is the same.
- A type can lead to such an application before its code is made, as `a::left::T` would. [Nested_applications](../../lib/nested_applications/nested_applications.mli) then goes through the bodies of those that are known (`add_those_in_bodies`). One of these can need another that is found only later, so it waits for that.
- `Symbol.Instance_id` has a constructor for the module `left` in `a`, `In_application`. It is known by the module `a` and the `left` of the body, and so is the same for every module that includes `main`.
- What is wrong with the code of `a::left` is reported at `two(int_key)`, as no other line of `main.clm` leads there. Notes say how: "`main::two` applies `main::counter`" (`with_functors_between` in the driver).

### The body of a functor in a functor uses the module around it

```c
// int_key.clm
type Key = int;
```

```c
// main.clm
module type Any {
    type Key;
}

module outer(elem : Any) {
    int count = 0;

    module inner(other : Any) {
        void add(elem::Key* a, other::Key* b) { count++; }
    }

    module own = inner(elem);
}

module int_key = #include "int_key";
module a = outer(int_key);
module p = a::inner(int_key);
```

The body of `inner` has names of its own and names of `outer`. Its Core is made once, and for `p` each name in there has to be found:

| In the body | Whose it is | In `p` | In `a::own` |
|---|---|---|---|
| `add` | `inner` | `p::add` | `a::own::add` |
| `count` | `outer` | `a::count` | `a::count` |
| `other::Key` | the parameter of `inner` | `int` | `int` |
| `elem::Key` | the parameter of `outer` | `int` | `int` |

```
int a::count = 0;

void a::own::add(int* a, int* b) {
  a::count = a::count + 1;
}

void p::add(int* a, int* b) {
  a::count = a::count + 1;
}
```

- A `Lookup.made_module` has the module around its functor, `outer`: that is `a` for both. A name goes outwards along these until it comes to the functor that declares it (`made_by`), or to the one that has the parameter (`argument`).
- For `p`, the table says that its functor is in `a` (`functor_in`). For `own`, the functor is written in the body that `own` is in, so the module around it is the one that is being made.
- `a::count` can be hidden by a module type, and then no table has a name for it. `Lookup.name` makes one from the `count` of the body and the module `a`. So `p` and `a::own` get the same name for it, also if `p` is in another file.
- A type goes the same way by the application alone, which has the one around it in it: `outer(int_key)::inner(int_key)`. `given_for` looks for a parameter in the inner arguments, and then in those around them.
- In the body of `outer`, `own` has the application `inner(elem)`, and `outer` is not applied yet. A parameter of `outer` then stays what it is.
- What the body of `inner` applies is not made for `a`, as `inner` is not applied by that. It is made for `p` and for `a::own`.

### A parameter's functor is the application that is given for it

```c
// sigs.clm
module type Any { type Key; }

module type Boxes {
    module boxed(elem : Any) : {
        type Box;
        int count(Box* box);
    };
}
```
```c
// impl.clm
module sigs = #include "sigs";

module boxed(e : sigs::Any) {
    type Box = struct { e::Key key; };
    int calls = 0;

    int count(Box* box) {
        calls++;
        return calls;
    }
}
```
```c
// int_key.clm
type Key = int;
```
```c
// main.clm
module sigs = #include "sigs";
module impl = #include "impl";
module int_key = #include "int_key";

module use(c : sigs::Boxes) {
    module ints = c::boxed(int_key);
    module again = c::boxed;

    int twice(ints::Box* box) { return ints::count(box) + ints::count(box); }
}

module a = use(impl);
```

The Core of the body of `use` calls `ints::count`, which the application `c::boxed(int_key)` makes. In the table, `use(impl)` has an entry for `c::boxed` (`Realized.given_functor`), in terms of its parameter `elem`:

| | |
|---|---|
| `application` | `impl::boxed(elem)` |
| `makes` | the `Box` and `count` of `c::boxed(elem)` are those of `impl::boxed(elem)` |

So `c::boxed` is a functor with no body of its own, as one that a file defines as another functor. In the place of a body it has the application that is given for it:

```
a                 use(impl)              has code
a::ints           c::boxed(int_key)      no code, only the module below
  in there        impl::boxed(elem)      the code of `boxed`, where `elem` is `int_key`
```

| In a body | Where it is looked up | In `a` |
|---|---|---|
| `ints::count` | `use` calls it: the `count` of `c::boxed` | goes on in `a::ints` |
| the `count` of `c::boxed` | `makes` | the `count` that `impl::boxed(elem)` makes |
| that one | the body of `impl::boxed` | defined there, and shown by `a` as `a::ints::count` |
| `calls` | the body of `impl::boxed` | hidden by all of them, so it gets a name from the module that it is in |

- The arguments of `c::boxed(int_key)` are named in the body of `use`, and those of `impl::boxed(elem)` where `use(impl)` is written. That can be another body, as for `module all(c : sigs::Boxes) { module inside = use(c); }`. So a `Lookup.given` has the module that is made from that one (`user`), and its names are looked up there.
- `Mono.run` gives the code of `impl::boxed(elem)` and nothing for `a::ints`. Both are the application `impl::boxed(int_key)`, and what is wrong with one application is reported once. So the empty one would hide a type that is too large in the other.
- `impl::boxed` can have `count` from a module that it only names. Then no application makes an `inside::ints::count`, and a call of it goes to that module. `test/cases/run/functor_in_parameter_two_deep` is such a program.
- Both modules have the types of one application, `impl::boxed(int_key)`. `Nested_applications` finds it: it goes from `c::boxed(int_key)` to `impl::boxed(elem)`, and puts in what the first has for `elem`. It does the same with `c::boxed(int_key)::Box`, which leads to `impl::boxed(int_key)::Box`.
- What is given for a functor can name a parameter that nothing is known of yet, as `elem`. It stays as it is until the functor is applied (`Stays`). Anywhere else, a parameter without an argument is a bug in the compiler (`Is_wrong`).
- The definition of `use` in a `.clm` can call its parameter `given` where the `.clmi` has `c`. Then the table has that `given::boxed` is `c::boxed(elem)` (`Realized.functors`), and an application has the rest.

### A functor in what it makes is in the module that is given

```c
// sigs.clm
module type Any { type Key; }

module type Makes {
    module outer(elem : Any) : {
        module inner(other : Any) : {
            type Pair;
            int count(Pair* pair);
        };
    };
}
```
```c
// impl.clm
module sigs = #include "sigs";

module outer(e : sigs::Any) {
    int calls = 0;

    module inner(o : sigs::Any) {
        type Pair = struct { e::Key first; o::Key second; };
        int count(Pair* pair) { return ++calls; }
    }
}
```
```c
// int_key.clm
type Key = int;
```
```c
// main.clm
module sigs = #include "sigs";
module impl = #include "impl";
module int_key = #include "int_key";

module use(m : sigs::Makes, k : sigs::Any) {
    module a = m::outer(k);
    module b = a::inner(int_key);
    module again = a::inner;
    int twice(b::Pair* pair) { return b::count(pair) + b::count(pair); }
}

module u = use(impl, int_key);
```

`use(impl)` has two entries for the functors of `m`. The second is in terms of the parameters of both:

| Functor | What is given for it |
|---|---|
| `m::outer` | `impl::outer(elem)` |
| `m::outer::inner` | `impl::outer(elem)::inner(other)` |

`u::a` and `u::b` have no code. Each has a module below it, which has the code, and the two have to be put together there:

```
u::a      m::outer(k)               u::b      m::outer(k)::inner(int_key)
  |                                   |
  v                                   v
impl::outer(elem)   <-------------  impl::outer(elem)::inner(other)
has `calls`           is in           uses `calls`
```

- The table says that the functor of `u::b` is in `u::a`. But the body of `inner` needs a module that `impl::outer` makes. `with_code_of` goes down from `u::a` until it is at one.
- So `u::b::count` adds to the `calls` of `u::a`, which no module type shows:

```
int u::a::calls = 0;

int u::b::count(Pair* pair) {
  int %1 = u::a::calls + 1;
  u::a::calls = %1;
  return %1;
}
```

- For the types, `Nested_applications` looks for `e` in the arguments of `impl::outer(elem)::inner(other)` and then in those of `impl::outer(elem)` around it (`given_in`).

### The queue comes to an end

If `f` applied `g`, and `g` applied `f`, the queue would never be empty. By its own names, a file can't say that, as a body sees only what is above it. With another file it can, and only the `.clm` of each says so. Another file can also have an alias for a functor that is further down here.

So before anything is made, `Lookup.check_functors_end` goes through the functors depth first. It starts from those of the file and from those that the file applies:

```
main::a  ---->  one::f  ---->  two::g
                  ^              |
                  +--------------+      error: functor `f` is applied in its own body
```

- `a::inner` and `b::inner` are one functor here, the declaration `inner`. A functor that is declared in the body of `f` counts as a part of it: what `inner` applies is also what `outer` leads to. So `outer(x)` in the body of `inner` is a circle, though making `outer` does not make anything for `inner`. More arrows than needed are no danger, as a program without a circle among these has none among fewer.
- A functor that is defined as another one has an arrow to it, as if its body applied it ([modules.md](modules.md)). A circle of these alone is a functor that is defined as itself.
- `use(coll)` has an arrow to `use`, and one to `coll::sorted` if the parameter of `use` declares `sorted` (`next_functors`). The body of `use` can apply what it gets, but only whoever writes `use(coll)` knows what that is. The message then has the note "`one::f` gives `two::f` to `app::app`".
- `c::sorted`, for a parameter `c`, has no arrow. What it is depends on the application around it, and whoever writes that has the arrow. So the arrows do not depend on the arguments, and there are only as many as the files have names in applications.

Without a circle, the queue comes to an end:

1. Put the functors in an order in which each arrow leads to a later one. Then the body of each can be written in the place of its name, from the last one on. No name is left, only parameters.
2. What is left can still apply a functor that it gets, and so copy a body. The module type of a parameter is written out, and the functors that it declares have parameters with smaller module types. So what is applied after such a step is always smaller in this sense, and it can't go on for ever. This is the reason why simply typed functions without recursion always return.

A functor can still be inside itself, so that alone is no circle:

```c
// app.clm
module sigs = #include "sigs";

module app(s : sigs::Step, e : sigs::Any) {
    module r = s::f(e);
}
```
```c
// steps.clm
module sigs = #include "sigs";
module app = #include "app";
module id = #include "id";

module f(e : sigs::Any) {
    module r = app::app(id, e);
}
```

`app::app(steps, x)` applies `steps::f(x)`, and that applies `app::app(id, x)`. The arrows only lead from `steps::f` to `app::app` and `id::f`. The whole program is `test/cases/run/functor_in_parameter_applied_in_itself`.

`make_all` remembers the applications that each one is inside of (`around`). If the same functor with the same arguments is there twice, the check was wrong, and that is an internal error rather than a compiler that never stops.

The number of applications can still double with each functor: see [performance.md](../performance.md).

### A type that only the code has can be too large

```c
// bytes.clm
type Key = struct { char[1000000000] all; };
```

```c
// main.clm
module bytes = #include "bytes";

module type Any {
    type Key;
}

module many(elem : Any) {
    int none() {
        elem::Key[2000000000]*? all = nullptr;
        return all == nullptr ? 0 : 1;
    }
}

module large = many(bytes);
```

The interface of `many` has only an `int none()`, so no phase before this one can say that `large` is wrong. The Core that `Mono` gives for `large` has the array with a `bytes::Key` in it. The driver looks for such types there (`check_sizes_of_made`), and has the application to report them at:

```
error: type is too large
    ┌─ main.clm:15:16
 15 │  module large = many(bytes);
    │                 ^^^^^^^^^^^ makes `bytes::Key[2000000000]`, which has too many elements
    = note: an element has 1000000000 bytes
    = note: only the code of `many` has this type
    = note: a type must be smaller than 2^60 bytes, as some C compilers accept nothing larger
```

- `Mono` itself does nothing for this. [Core_layout](../../lib/core_layout/core_layout.mli) goes through the types in the order in which C needs them (`Aggregates`), so the parts of a type have a size before the type does.
- What the functor shows was checked by `Interface`, and an error there stops the compiler before this. So every type that is found here is only in the code.
- So if an application has a type that is too large in what it shows, and another only in its code, the second is reported once the first is corrected. `Mono` would find both, but the first is reported already, and it would be there twice.
- A struct that the body declares, and that neither its code nor an abstract type uses, is not in the Core, so it is not an error.

An abstract type is looked at also if the code does not use it, as another module can. Say `many` is in `many.clm`, and `Any` and `bytes` are as above:

```c
// many.clm
module type Any {
    type Key;
}

module type CellOf {
    type Cell;
}

module many(elem : Any) : CellOf {
    type Cell = struct { elem::Key[2000000000] all; };
}
```

```c
// user.clm
module bytes = #include "bytes";
module many = #include "many";
module a = many::many(bytes);
```

```c
// main.clm
module user = #include "user";

int main() {
    user::a::Cell*? none = nullptr;
    return none == nullptr ? 0 : 1;
}
```

- The Core of `a` is empty. `Instance.make` gives the struct beside it (`abstract_types`), so the error is at `many::many(bytes)`. The C has only what the code uses, so it does not change.
- `clamc main.clm` has no error, as `main` needs only the name of the hidden `Cell`. The error is in `user.clm`, and `clam build` compiles that too.
- If the module type shows the type, as `CellOf<Cell = elem::Key[2000000000]>` does, the Core of `main` has it. But `main.clm` has no application to report. `Mono` knows the other applications too, and what their abstract types are (`known_abstract_types`). So `clamc main.clm` then shows the error of `user.clm` (`check_sizes_of_program`). It does not compile `user.clm`, so it does not find what else is wrong there.
- A type can be too large with no application that makes it, but only if it is from a C header. A type that is written in Clam was checked when its file was read. C accepts a `struct most { char all[1152921504606846976]; };`, which has 2^60 bytes, and Clam's own struct for an array of that size is an error in C. That is an error about the whole file, "this module uses a type that is too large". A note names the struct and its header.

### The body can be behind an interface

If `coll.clmi` declares `cell` and `coll.clm` has the body, then nothing in the table of `main` says what the `holds` or the `Cell` of `CellOf` is in the body. That is the middle column above. `Lookup` sees that `coll` is in `declare_functors`, and asks for `coll.clm` as it does for a module that a `.clmi` declares. The table then has all of it, and the rest is as before.

- The body has the names of its own parameter, which the application in `main` knows nothing of. With `cell(elem : Ord)` in the `.clmi` and `cell(e : Ord)` in the `.clm`, the table of `coll.clm` also has that `e::Key` is `elem::Key`, and the application has that this is `int`. An application in `coll.clm` has something for `e::Key` itself (`type_in_application`).
- `main.clm` is checked before that, against `coll.clmi` alone. A change of the body can't give `main.clm` an error, and does not change `main.c`. The C of `main` has only the name of a hidden struct, as `main` can't look into it.
- The driver needs `coll.clm` for the body itself too (`implementation_with_functors`). It is read once for both.
- If there is no `coll.clm`, an application is an error, and only including `coll` is not.
- What is wrong with the code of an application only for these arguments is found after `Mono`, as for any functor, such as a type that is too large. It is reported at the application, in `main.clm`. `Interface` reports what `coll.clmi` says already, as with `module many(elem : Any) : CellOf<Cell = elem::Key[2000000000]>;`.

### An application can pass a value of size 0 to `...`

```c
// log.clm
module stdio = #include "<stdio.h>";

module type Any {
    type Key;

    Key make();
}

module log(elem : Any) {
    type Entry = struct { elem::Key key; };

    void add() {
        Entry entry = { elem::make() };
        stdio::printf(c"%d", entry, 1);
    }
}
```

```c
// empty.clm
type Key = struct {};

Key make() {
    return {};
}
```

```c
// main.clm
module log = #include "log";
module empty = #include "empty";

module a = log::log(empty);
```

`Check` rejects what C cannot take for `...` where it is written, and an `Entry` is fine there: for most arguments it is a struct with something in it. Only the Core of `a` shows that it has size 0. [`Core_layout`](../../lib/core_layout/core_layout.mli) finds such an argument among the calls in it (`zero_for_dots`), and the driver reports it at the application (`check_variadic_arguments_of_made`):

```
error: cannot pass `log::log(empty)::Entry` to a variadic function
    ┌─ main.clm:4:12
  4 │  module a = log::log(empty);
    │             ^^^^^^^^^^^^^^^ makes `log::log(empty)::Entry`, which has size 0
    = note: the code of `log` passes one to a variadic function
    = note: standard C has no type of size 0, and an empty struct has size 1 in C++
```

Nothing else about such an argument can change here. These are all the rules for one:

| argument for `...` | in `Check` | can an application change it? |
|---|---|---|
| `int[2]`, `int[]` | an error | no |
| `elem::Key` | an error, also if every `Key` is an `int` | no |
| a struct | an error if it has size 0 | yes, its members can get size 0 |
| `short`, `bool`, `float` | fine, and C promotes it | no, as the type is written |

## A type that is defined as itself is reported at its definition

A definition can lead back to its own type through several files:

```c
// types.clm
module type Any { type Key; }

module type CellOf { type Cell; }
```

```c
// ints.clm
type Key = int;
```

```c
// coll.clmi
module types = #include "types";

module same(elem : types::Any) : types::CellOf;
```

```c
// coll.clm
module main = #include "main";

module same(e : types::Any) : types::CellOf {
    type Cell = main::Two;
}
```

```c
// main.clmi
type Two;
```

```c
// main.clm
module coll = #include "coll";
module ints = #include "ints";
module same = coll::same(ints);

type Two = same::Cell;
```

`main.clm` alone does not show it, as the module type of `same` hides what `Cell` is. `Mono` reads `coll.clm`, and comes from `Two` over `Cell` back to `Two`:

```
error: type is defined as itself
    ┌─ main.clm:5:12
  5 │  type Two = same::Cell;
    │             ^^^^^^^^^^ refers to the type being defined
```

- `Lookup` notes each type that it follows ([`Followed`](../../lib/mono/followed.mli)), so the error has the whole circle and not only the type where it closed. It does so for the modules that lead to each other too.
- That matters if the circle closes at something without such a definition, as at `own` in `types/module_declared_cycle_through_own`. The error is then at another module of the circle.
- `Mono` knows symbols and paths of modules, and not places. The driver looks for one in the syntax ([`Type_places`](../../lib/type_places/type_places.mli)).
- The definitions of the circle in other files are notes, as in "`b.clm` defines `B` as `a::A*?`". A diagnostic can only show lines of one file.
- A definition in the file that is compiled comes first. If it has none, the error is at a definition in one of the other `.clm` files that were read (`at_definition`). The user of a type does not have to look for the file that is wrong.

## Finding, deciding and replacing are three modules

`Lookup` follows a name through the table to what it really is. `Real_core` decides what is left in the Core: which structs, imports and headers. Neither looks at a statement. `Core_map` goes through the Core and rebuilds it with other types, structs and globals in it. The two meet in a `mapper`, which is three functions:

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

A function of a module can leave out a `restrict` that the member of its module type has (`DESIGN.md`, "A module's function can leave out a `restrict` that its module type has"). So after `module times : Getter = plain;`, a use of `times::get` becomes `&plain::get` with the type of the member, `int(int* restrict, int)*`, where `plain::get` is defined as an `int(int*, int)`. `Core_check` accepts a function whose type only adds a `restrict` on a parameter to that of its import (`Core_type.signature_converts`). If two module types show one function with two types, it is imported with both (`Real_core.once`), and the definition has to convert to each. C finds the two compatible, as it leaves out that `restrict` when it compares them (`test/cases/run/restrict_left_out_by_implementation`).

## Where to look

1. [mono.mli](../../lib/mono/mono.mli), for what goes in and what comes out, and `lib/mono/realized.ml` for the table.
2. [lookup.mli](../../lib/mono/lookup.mli), which follows a name, and [real_core.mli](../../lib/mono/real_core.mli), which puts the result in the Core.
3. `core` in `lib/mono/mono.ml` for a module, and [instance.mli](../../lib/mono/instance.mli) for the code of an application. `make_all` in `mono.ml` has the queue.
4. [core_map.mli](../../lib/core_map/core_map.mli), for what is asked about each part of Core.
5. `realized` in `lib/interface/interface_intf.ml`, and `Lower.realized` in `lib/lower/lower.ml`, for where the table comes from.
6. `generate` in `lib/driver/driver.ml`, which runs `Lower`, `Mono` and the checks, and `body_of_functor` there.
