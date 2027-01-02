# Modules

`Modules` is the first phase after parsing. It finds which names the top level of a file declares: functions, variables, types, constants, modules and module types. Each gets a symbol, which says which definition it is, whatever name it is used by. The result is a `Modules.t`.

```
 syntax of a .clmi or .clm        what the driver finds
 (Ast.file)                       for each #include
              \                      /
               \                    /
             of_interface, for a .clmi
             of_implementation, for a .clm
                  /        |          \
          Modules.t    noted_names     diagnostics
          /        \        |
     Resolve  Interface   an editor (Named)
```

Function bodies are not read. A `Modules.t` has no links to a syntax tree, and it does not contain what it includes: see "An included file is known by its id" below.

## Two modules, step by step

```c
// shape.clmi
type Point = struct { int x; int y; };
int area(Point corner);
```

```c
// shape.clm
int area(Point corner) {
    return corner.x * corner.y;
}
int hidden() {
    return 1;
}
```

```c
// main.clm
module shape = #include "shape";
module s = shape;
using shape::Point;

int area(int side) {
    return side * side;
}

int main() {
    Point corner = { 3, 4 };
    return s::area(corner) + area(2);
}
```

**1. The functions, variables and types of `main.clm`.** They get symbols in the order they are declared: `area#0` and `main#1`. A symbol is a module and an index in it, so this `area` is `area#0` of `main`.

**2. The `#include`.** The driver reads `shape.clmi` for it, with this same phase. That gives a module with `Point#0` and `area#1`. The name `shape` in `main` is bound to it.

**3. The alias.** `module s = shape;` binds `s` to the same module.

**4. The `using`.** `Point` is noted as a name that this file can use alone. It stands for `Point#0` of `shape`.

What `main.clm` gives is then:

```
 declares    area   -> area#0 of main
             main   -> main#1 of main
 modules     shape  -> the module shape { Point#0, area#1 }
             s      -> the same one
 used        Point  -> Point#0 of shape          only for this file
```

**5. The bodies**, which are for the next phase. `Resolve` finds `area#1` of `shape` for `s::area`, and `area#0` of `main` for `area`. The generated Core has both (from `clamc --emit-core`, where only the start is shown):

```
type Point = struct { int; int; };

import int shape::area#1(Point);

int main::area#0(int side) {
  int %1 = side * side;
  return %1;
}
```

`main` was compiled without looking at `shape.clm`. So `hidden` does not exist for it:

```c
module shape = #include "shape";
int main() {
    return shape::hidden();
}
```

```
error: cannot find `hidden` in module `shape`
    ┌─ main.clm:3:19
  3 │      return shape::hidden();
    │                    ^^^^^^ not found in `shape`
```

## The driver reads the files

This phase is pure. The driver passes it a function from the name in an `#include` to the module. That function also says when there is no such file, or when the include would close a cycle.

The name says where the driver looks. `#include "shape"` is `Beside "shape"`, and is looked for only in the directory of the including file. `#include "<shape>"` is `In_include_paths "shape"`, and is looked for in each `-I` directory in order, where the first one that has `shape.clmi` or `shape.clm` wins. `Driver.included_module` does both, and `clam` uses it too to find the files of a program.

Only an interface can be part of a cycle. The driver reads the `.clmi` of the module that is compiled first, by itself. An include of that module which is found later, while its `.clm` is read, gets this interface.

A cycle through the module that is compiled is reported in that module, at the include that leads into it (`cycle` in `driver.ml`), and not in the file that closes it.

A module with no `.clmi` shows what is in its `.clm`. The driver uses `of_implementation` for one that is included, and no error in its bodies is reported there.

## The definition keeps the symbol of the declaration

`of_implementation` starts from the module that the interface gave, if there is one:

```
 shape.clmi    Point#0   area#1
                 |         |
 shape.clm     Point#0   area#1   hidden#2
                         now with a definition
```

So `shape.clm` and the modules that include it agree on what `area` is, though the others never read the `.clm`.

- The module in a symbol is identified by the path of its file, with links followed and no extension. Two paths to one file are one module.
- Indexes are given in the order that names are declared, the interface first. `Resolve` numbers the locals of a module after its top level.

## Each name that declares a symbol is noted beside the module

A `Modules.t` knows what a module declares, but not where, as the modules that include it only need the symbols. An editor needs the places, to go to a declaration. So `declare` notes each name that it declares (through `record` and `note_declared_name`), with the symbol that the name has once it is declared, in a list beside the module (`Modules.read.noted_names`, as a `Declares`):

```c
// shape.clmi
type Point = struct { int x; int y; }; // `Point` declares Point#0
int area(Point corner);                // `area` declares area#1
```

```c
// shape.clm
int area(Point corner) { // `area` declares area#1 again: the symbol of the .clmi
    return corner.x * corner.y;
}
```

The names in a module type in braces, in the body of a module or a functor, and in the module type of a parameter are noted too. Each body is read with a scope of its own, and `after` adds what that scope noted to the one around it. A file that is read again until its definitions are right (`read_until_right`) starts each reading with an empty list, so only the last reading counts.

A name that clashes with one above, which is reported, declares the symbol of the one above. A generic function or type, or an abstract type in a `.clm`, has no symbol, and its name is not noted.

A compile pays a cons and a block of two fields for each. The driver turns them into entries of the table of the file only when an editor asks for it, or if something is `deprecated` (`Named.add_noted_by_modules`, [semantic.md](semantic.md)). A declaration is in a module type if its symbol's owner is a `Module_type`, as every symbol in the braces of one has.

The name of each module, functor and module type that the phase declares is noted in the same list, with what it stands for from there on (`Declares_module` and `Declares_module_type`), where `add_module`, `add_or_define_module` and `add_module_type` give it to the name. A functor has its name among those of modules, so `Declares_module` has a `Modules.module_`, `Plain` or `Functor`. Each says whether the declaration makes what it names, or is an alias (`Modules.naming`):

```c
module type Ord { // `Ord`: Declares_module_type, Made_here
    type Key;
}

module ints { // `ints`: Declares_module, Made_here
    type Key = int;
}

module same = ints;      // `same`: Declares_module, an Alias of `ints`
module s : Ord = ints;   // `s`: Declares_module, Made_here
module type Again = Ord; // `Again`: Declares_module_type, an Alias

module keep(elem : Ord) { // `keep`: Declares_module of the Functor, Made_here; `elem`: Declares_module, Made_here
    module own = elem;    // `own`: Declares_module, Made_here, as a name for a parameter is a module of its own
}

module again_keep = keep; // `again_keep`: Declares_module of the Functor `keep`, an Alias
```

A functor that a `.clmi` declares and its `.clm` writes with a body is one functor, with one id, as `functor_of_interface` gives the body the id of the declaration. So both names are noted with that id: `cell` in `module cell(elem : Ord) : Counter;` in the `.clmi`, and `cell` in `module cell(e : Ord) { int count() { return 1; } }` in the `.clm`. `add_or_define_module` notes the second after `define_functor` has bound the name.

A `.clm` can also define what its `.clmi` declares by an alias. Then the name is noted with what the `.clmi` declares, and not with what it names, as `Defines_declared` (`note_definition_name`):

```c
// coll.clmi
module type Any { type Key; }

module cell(elem : Any) : Any<Key = elem::Key>;
module again(elem : Any) : Any<Key = elem::Key>;
```

```c
// coll.clm
module cell(e : Any) { type Key = e::Key; } // `cell`: Declares_module of the Functor `cell` of `coll.clmi`, Made_here

module again = cell; // `again`: Declares_module of the Functor `again` of `coll.clmi`, Defines_declared
```

After it, `again` in `coll.clm` stands for `cell`, which the functor of the `.clmi` is defined as (`defined_by_others`). But the name itself is the one declaration of `coll.clm` that defines `again`, so an editor needs it as one. The same holds for an alias in a body whose module type declares its name, as `t` in `module f(e : Shape) : R { module t = one; }` for a `module t : Shape;` of `R`. It costs what `note_module_name` costs: the same note, with another module in it.

An editor goes to the first name that makes a module, as a path can only name what is declared above it, and an alias only names it again. A declaration that is rejected notes nothing, and neither does one whose module or functor is not known, as a functor with a body in a `.clmi`. Each costs a cons and a block of five fields, and there are few.

The same list has the names of each path that the phase looks up itself, as the next section says.

## What is declared must be defined

Each name is `Defined`, `Extern` or `Needs_definition`. What still needs a definition at the end of the `.clm` is an error.

| Declaration | In a `.clmi` | In a `.clm` |
|---|---|---|
| `int area(int side);` | needs a definition | needs a definition |
| `int count;` | needs a definition | defined, but `Check` rejects it without an initializer |
| `type Canvas;`, an abstract type | needs a definition | an error |
| `type Id = int;` | defined | defined |
| `constexpr int LIMIT = 64;` | defined | defined |
| `constexpr int twice(int n) { return n * 2; }` | defined | defined |
| `extern int putchar(int c);` | extern, as C has it | extern |

A `constexpr` constant has its value where it is declared, so it is a `Constant` that is defined there, as an enumerator is. A `constexpr` function in a `.clmi` has its body there. A `.clm` inherits both of its `.clmi`, and a module a constant of its module type. Writing one again is the error that a type gets, also without the body or without `constexpr`:

```c
// main.clmi
constexpr int LIMIT = 64;
constexpr int twice(int n) { return n * 2; }
```
```c
// main.clm
constexpr int LIMIT = 64;    // error: `LIMIT` is already defined by the module's interface
int twice(int n);            // error: `twice` is already defined by the module's interface

int main() { return LIMIT; }
```

`Extern` is apart from `Defined` for the message only: an `extern` declaration of the `.clmi` can be written again in the `.clm`, if it is `extern` there too.

Without a value it is `a constant needs a value`, also in a module type: no module could give it one there (`DESIGN.md`, "No constant depends on the parameter").

With `int blank(int n);` in `main.clmi`, and no `blank` in `main.clm`:

```
error: missing definition of `blank`, a function that the module's interface declares
    = in main.clm
```

## A `constexpr` function runs at compile time where a file defines it

`Modules` decides where `constexpr` on a function does something (`function_constexpr` in `modules.ml`). It does in a function with a body, at the top of a `.clm` or a `.clmi`, or in a module written in a `.clm`. Everywhere else the mark is reported at the keyword, and the function is then an ordinary one:

| Where | What is reported |
|---|---|
| in a module type | `a \`constexpr\` function in a module type is not supported`, as the language has not decided it (`DESIGN.md`, "`constexpr` functions") |
| in a `.clmi`, without a body | `` `constexpr` function declared without a body in an interface ``, as the files that include it need the body |
| in a `.clm`, without a body, as `constexpr int later(int n);` | not implemented yet |
| in a functor | not implemented yet |
| with `extern`, a function of C | not implemented yet |

```c
module type Any { type T; }

module holds(elem : Any) {
    constexpr int twice(int n) { // error: a `constexpr` function in a functor is not implemented yet
        return 2 * n;
    }
}
```

## A name is `extern` everywhere or nowhere

This holds for all of its declarations, and for the `.clmi` and the `.clm` together. A module that sees only the `.clmi` would otherwise link against the wrong symbol: an `extern` name is the linker's name itself, and any other has the module in it.

An `extern` with a body or an initializer is reported here too. It still counts as only a declaration.

## What can be declared twice

| Declared twice in a file | |
|---|---|
| a function, with one body or none | allowed |
| a function with two bodies | an error |
| a variable | an error. C23 allows `int x; int x;` at file scope, as tentative definitions |
| a type | an error, as in OCaml |
| a module, a functor or a module type | an error |
| two things of different kinds, as a function and an enumerator | an error |

The interface and the `.clm` can both declare a function or a variable, as one declares it and the other defines it. A type that the interface already defines cannot be defined again.

What is reported is then left out, and the first declaration alone counts:

```c
module type Shape {
    type Colour = enum { RED, GREEN };
    Colour GREEN(Colour c);
}
```

`GREEN` is an enumerator, and a module that is matched with `Shape` needs no function of that name. The phase gives the name its symbol and its kind, and `Interface` skips a declaration of any other kind. Otherwise the symbol of an enumerator would have the type of a function.

A `type Key;` with a `type Key = long;` below it is the exception: it's not clear which one is wrong. The type stands for an error, so that nothing more is said of it.

## Modules and `using`s are read in order, and the rest is not

The declarations of a file are gone through twice:

```
 type Point = shape::Point;           first
 module shape = #include "shape";     second
 using shape::area;                   second
 int twice(Point p) {                 first
     return 2 * area(p);
 }
```

The first time is for functions, variables and types, whose order does not matter. The second is for modules, module types and `using`s, one after another. It comes second because a name given by a `using` can clash with any function, variable or type of the file.

The path in a `using` or an alias is looked up with what the second pass has reached. So it sees only what is above it, and cannot lead back to itself:

```c
module s = shape;
module shape = #include "shape";
```

```
error: `shape` is used before it is defined
    ┌─ main.clm:1:12
  1 │  module s = shape;
    │             ^^^^^ used before its definition
  2 │  module shape = #include "shape";
    │         ----- `shape` defined here
    = note: the path of a module or a module type in a declaration sees only what is above it
    = help: move the definition of `shape` above this
```

To say this, the phase first collects where the file gives each name that a module can have (`first_named`): by a module declaration, or by `using m::name`.

- The error is there also if a module that is opened whole has a `shape`. The name would otherwise mean one module in this path and another in the rest of the file.
- The names of `using m::name` count even if they turn out not to be modules.
- A module type and a functor have names of their own, with those of the file around them. A name that the file gives further down is no error in one that opens a module with that name: the name is looked for from the inside out, and the opened module is found first.

Everything else is looked up in the finished `Modules.t`, by `lookup`. So a function can use an alias that is declared below it.

`lookup` gives, with what the last name of the path stands for, the token of that name and each module that the path went through (`Modules.looked_up`). For `draw::shape::Point` that is `Point#0` of `shape`, the token `Point`, and the modules of `shape` and of `draw`, the last first, each with its token. Nothing needs them in the order of the text, so they are not turned around. `Resolve` and `Interface` note these for an editor ([semantic.md](semantic.md), "A path is noted by the phase that looks it up"). The modules are found on the way anyway, so each lookup costs a record of four words and an option of two for the last token, and each module a cons and a pair.

The paths that this phase reads give the same, and it notes them in `noted_names` with the names that it declares:

```c
module coll = #include "coll";

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module b = coll::cell(int_ord); // `coll::cell` and `int_ord`: two Module_path
using module int_ord;           // `int_ord`: a Module_path
module s : coll::Ord<Key = int> = int_ord; // `coll::Ord`: a Module_type_path,
                                           // `Key`: Refines, `int_ord`: a Module_path
```

`Refines` has the symbol of the `Key` of `coll::Ord` itself, and not that of the instance that the refinement makes. A path that finds no name, as `missing` in `module a = missing;`, is not noted, and a path that is not looked up is not either: the arguments of an application that is rejected before they are compared, as `f(ints, ints)` for a functor of one parameter, and the paths in a declaration that is skipped, as a functor with a body in a `.clmi`. A `using` gives the path of the module it reads from (`Using_names.brought_in.module_path`), and each name that it brings in, below.

## An included file is known by its id

```c
// point.clmi
type Point = struct { int x; int y; };
```

```c
// shape.clmi
module point = #include "point";

type Box = struct { point::Point low; point::Point high; };
```

```c
// main.clm
module shape = #include "shape";

shape::point::Point origin = { 0, 0 };
```

The `Modules.t` of `main` has the id of `shape` for the name `shape`, and that of `shape` has the id of `point`. The modules themselves are in a table, a `Loaded.t`, which the driver fills as it reads the files:

```
main      shape -> File "shape"            Loaded.t
                         |                 "point" -> the Modules.t of point.clmi
                         +---------------> "shape" -> the Modules.t of shape.clmi
                                                        point -> File "point"
```

To find `shape::point::Point`, `lookup` takes each of the two from the table. So what is known of a file is as large whatever it includes, and whatever that includes. That matters for its artifact ([interface_artifacts.md](interface_artifacts.md)), which would otherwise have a copy of each file below it.

- A `place` says where a module is: `File id`, or `Here m` for one that is no file, as the body of `module m { ... }`, an instance, or what a functor makes. C headers are `Headers`: see "An import of C headers is known by its files and its includer" below.
- What is kept for a later phase has places: the modules by their names, what a `using` opens, what an alias stands for, and what is given for a parameter or a module type. `find_module`, `lookup` and `pair_with` give the modules themselves. Only for an argument and the pairs of an application does a caller look them up, with `Loaded.at` and `pairs_at`.
- The table is an argument, `~loaded`, of each function that can go from a module to another one, as `find_module`, `lookup` and `pair_with`. It is a value. Each `#include` gives the table with all that was read so far (`found_module`).
- A module is a `File` only if the table has that very value (`Module_contents.place`). A `.clm` has the id of its `.clmi`, and the table has the `.clmi`. So what only the `.clm` declares is never looked for there.
- Two files that include `point` have the same id for it, so `point::Point` is one type in both.
- A module type of another file, as in `module type Mine = shape::S;`, is kept as it is, and not its file.

The alternative was one table for the whole compiler, as the persistent environment of `ocamlc`. Then it would not show which functions read it, and two checks in a language server would have to take turns.

## An import of C headers is known by its files and its includer

```c
// counter.h
static int counter = 0;
```

```c
// lib.clm
module h = #include "counter.h";
```

```c
// main.clm
module h = #include "counter.h";
module lib = #include "lib";

int main() {
    h::counter = 1; // the copy of `main`
    return lib::h::counter; // error: using a `static` variable of a C header through another file is not supported
}
```

Both files include one header, and `counter` is one symbol. But each C file has its own copy of a `static` variable, so each name of a header remembers the file that included it (`Symbol.include_by`). A `place` for headers says both:

```
main      h   -> Headers { counter.h, included by main }
lib       h   -> Headers { counter.h, included by lib }
```

- The driver adds each import to the `Loaded.t` when it follows the `#include`, also for a file whose artifact it uses.
- The names with the includer in them are made when something first asks for them, as `<stdio.h>` has hundreds and most files that reach it never look into it.
- The `.clmi` and the `.clm` of a module have one id. If both include a header, that is one import.

The alternative was to keep only the files, and to add the includer to each name that is looked up. Then each place that reads the names of a module has to do that, and one that forgets it still compiles.

## An alias is the module itself

An alias binds its name to the `Modules.t` that the path leads to. Nothing after this phase knows that there was an alias: what is named through it has the symbols of the module itself.

A name for a parameter of a functor is no alias: see "A name for a parameter is a module of its own" below.

## A name of a module is known by the module that binds it

Two aliases of one module stand for one `Modules.t`, so what a name stands for does not say which alias it went through. A rename needs that ([semantic.md](semantic.md), "A rename follows what is matched by name"). So the phase notes, with each name of a module, a functor or a module type, the module that has the name among its names:

```c
// one.clm
module type Any { type Key; }

module s : Any<Key = int> { type Key = int; }

module t = s; // `t` is bound in `one`, and `s` is bound in `one`

t::Key first = 1; // `t` is bound in `one`, as the `t` above
```

```c
// two.clm
module one = #include "one";

module t = one::s; // `t` is bound in `two`, and `s` in `one`

t::Key second = 2; // `t` is bound in `two`: another name than the `t` of `one.clm`
```

Both `t` stand for the module `s`, but one is bound in `one` and the other in `two`. A declaration notes the module that it adds the name to (`bound_in` of `Declares_module` and `Declares_module_type`). A path notes the module that its first name was found in (`first_found_in` of `looked_up`): the module itself, one around it, or the one that a `using` takes the name from. Each other name of a path is found in the module before it, so it needs nothing more. A path of one name to an entity notes none, as a symbol is known by its id.

The module is the value itself, so a declaration pays a field, and a path a field and the block of an option. The note keeps the module alive: for the name of a declaration, the file as it was read so far. `Module_map` knows a module by its file, or by its instance, and so it is the same in every check of the file: the `.clmi` and the `.clm` of a module are one file, and an instance has the same id each time it is made.

## A `using` is only for its own file

It is kept in the `Modules.t` (`used`), in two forms: the names that were given one by one, and the modules that were opened whole. `find`, which looks at what a module declares, does not see either. So a path from another module does not see them.

`lookup` goes through these places, and the first that has the name counts:

1. what the module declares
2. the names given one by one
3. the modules opened whole, which are searched only when a name is looked up
4. inside a module type or a functor, 1 to 3 again for what is around it
5. the prelude, which has names such as `size_t`

Each name that a `using` gives one by one is noted as a path of one name in the module that the `using` takes it from (`Using_names.names_named`): `Point` in `using shape::{Point};` uses the `Point` of `shape`, and is bound there. A name can stand for an entity, a module and a module type at once, as `Point` in `using shape::Point;` can be a type, a module and a module type. It is then noted once for each, and the table of names keeps each ([semantic.md](semantic.md), "A path is noted by the phase that looks it up").

Two opened modules can both have a name. That is an error only where the name is used. With an `other.clmi` that also declares an `area`:

```c
module shape = #include "shape";
module other = #include "other";
using module shape;
using module other;
int f(Point p) { return area(p); }
```

```
error: `area` is ambiguous
    ┌─ main.clm:5:25
  5 │  int f(Point p) { return area(p); }
    │                          ^^^^ ambiguous name
    = note: it is in both `shape` and `other`
    = help: write its path, or choose one with `using shape::area;`
```

## All C headers are one module

C has one set of names for all headers, so every module made from headers has the same id. Two such modules can still have different names in them, so they are compared as values, and what they declare is compared by symbol.

Some macros of a header cannot be used. They are kept apart (`unusable_macros`) and looked at only when a name was not found, for an error that says why. With `#define TWICE(x) ((x) * 2)` in `geo.h`:

```c
module geo = #include "geo.h";
int f() { return geo::TWICE(3); }
```

```
error: cannot use `TWICE`, a macro with parameters
    ┌─ main.clm:2:23
  2 │  int f() { return geo::TWICE(3); }
    │                        ^^^^^ macro with parameters
    = note: its parameters have no types, so it cannot be imported as a function
```

## Module types

A module type is a `Modules.t` too: what a module of it declares.

```c
module type Ord {
    type Key;
    type Pair = struct { Key* first; Key* second; };
    int compare(Pair* pair);
}
module type Ints = Ord<Key = int>;
module type Same = Ints;
```

```
 Ord     Key#0   Pair#1   compare#2
 Ints    Key#4   Pair#5   compare#6       3 is the index of the instance
 Same    is Ints
```

It is read as an interface is, with a scope around it (`around`) for the names of the file. It is in the same second pass as modules, so its path sees only what is above it.

- What it declares has symbols of the file, numbered after those above it.
- `written` has the module types of a file by their offset, as `Interface` goes through the syntax again to read the types in them. It asks for what a node made with a function for each kind of node, such as `written_body` and `written_refinement`.
- `S<N = T>` is an instance of `S` (`instantiate`): every name in it has a symbol of its own, and `N` is complete. `S` can define `N` already, and then `Interface` compares the two ([check.md](check.md)). `Interface` gives each symbol its type, from that of the symbol in `S` that has the same name.
- The body of a struct or an enum is a type of its own in each instance, so a `Body_id` has the `Instance_id` of the one that it is from. `has_body` tells whether a body is the module type's own.
- The symbols and bodies of a module type have another owner than those of the file: `Module_type` and not `File` ([owner.mli](../../lib/symbol/owner.mli)). `Lower` and some messages need to know that. It is not a part of what makes two symbols equal.
- An alias, `module type A = B;`, is the same `Modules.t`.
- Modules and module types are compared by their ids (`same_declaration`), and `==` never decides whether two are one. An interface that is read from an artifact is a copy, so one module can be two values.
- A module type in braces is known by its file and where it is written there (`braces`). Its place alone is not enough, as another file can have one at the same offset.

## A module with a module type has names of its own

```c
module shape = #include "shape";
module type Shape { int area(int side); }
module s : Shape = shape;
```

`s` is an instance of `Shape`, made as for `S<N = T>`. So `s::area` has another symbol than `shape::area`, and a struct in `Shape` is another type in `s`. An alias, `module s = shape;`, would be `shape` itself.

- What is in `s` has the owner `Module ["s"]`. Errors write `main::s::Point` with it, and `Lower` tells what is in a module from what is only in a module type.
- `Name_matching.mismatches` checks that `shape` has every name in `Shape`, for the same kind of thing. If it does not, `s` is `Unknown`:

```c
module shape = #include "shape";
module type Shape { int area(int side); int volume(int side); }
module s : Shape = shape;
```

```
error: module does not have everything that its module type declares
    ┌─ main.clm:3:20
  3 │  module s : Shape = shape;
    │                     ^^^^^ missing `volume`
```

`written` keeps the instance together with `shape` (`Ascribed`), for `Interface` to compare the types ([check.md](check.md)). [mono.md](mono.md) shows what becomes of `s` in the end.

## A `.clmi` can keep to itself which module it has

```c
// lib.clmi
module type Shape { int area(int side); }
module s : Shape;
```

```c
// lib.clm
module shape = #include "shape";
module s = shape;
```

Whoever includes `lib` can use `lib::s`, and is not told that it is `shape`.

- In the `.clmi`, `s` is an instance of `Shape`, as for `module s : Shape = shape;`. It is `Declared` in `written`, and one of the `undefined_modules`.
- In the `.clm`, `module s = shape;` is what defines it. From there on `s` is an alias of `shape`, as any other: `s::area` is the symbol of `shape::area`. `written` has the instance and `shape` together (`Defined`), and `Interface` compares them.
- Above its definition, `s` is not among the names of the `.clm`. It is one of the `awaited_modules`. So `module s = s;` is an error. An alias of it in the interface waits too. Its use above the definition is an error that names the definition of `s` (`First_named.with_aliases_of`).
- A file can include one that includes its interface: `module s = a::lib::s;` in `lib.clm`, where `a` includes `lib`. That names the `s` of `lib.clmi`, so `s` would be defined as itself, which is an error (`leads_back_to`). Two can lead to each other in the same way, and the error is at the one that closes the circle.
- Such a definition is never among the `definitions` of the state (`define_module`). So following them from one module to the next always ends, and `defined_as` raises if it meets a module twice.
- A circle can also come from a mistake. If `module q = #include "missing";` has to have `u` as its `inner`, then `q::inner` is `u` after the error, and `module u = q::inner;` is `u` too. That is not reported.
- The `.clmi` can have an alias too, `module again = s;`. It waits with `s`, and is `shape` with it (`define_module`).
- `written` gets the two at the end of the file. A `module b = user;` above can have to have `s` as its `inner`, and `user` has `shape`. That is right only because of `module s = shape;` further down. So `define_module` compares what it can already tell, and `compare_with_definitions` does it again once all is defined. If `s` has no valid definition by then, `b` stays what the interface declares, and so does each module that depends on `b` in turn. The same goes for `module m : S = a;`.
- A definition that turns out to be wrong only then has been used by what is below it: after `module local = b;`, `local` is `user`, and `b` is what the interface declares. So their types would not fit, which is no mistake of its own. `read_until_right` reads the file again, and this time `b` is what the interface declares from the start. The first reading is dropped, with what it reported. A file whose definitions are right is read once.
- All the definitions that are wrong whatever the others are come from one reading, so a thousand wrong ones take two readings and not a thousand. After `module c = b;`, `c` is `user` too and is found wrong with `b`. In the second reading it is another module than it was, so it is looked at again, and only `b` is reported.
- A definition can also be wrong only because of another that is taken back: `module q = users;` has to have `u` as its `inner`, and `module u = b::inner;`. `u` is another module once `b` is what the interface declares. So at the end of a reading, each one that was found again is compared once more (`look_at_found_again`). If it is right now, it is no longer taken for wrong, and the file is read again.
- The readings come to an end because the `Confirmed` definitions only grow in number. The first of those that were found wrong is always confirmed by the next reading, as everything above it is read as before, and it is the same module again.
- That goes for `module s = a::lib::t;` too, where `a` includes `lib` and `t` can be defined further down. The path gives the `t` that the interface declares, in every reading.
- That first one is not compared once more. So it can be reported although it is right after another is taken back. A right program is not rejected by this, as its first reading finds nothing wrong.
- `read_until_right` raises if a reading confirms none of those that it was given.
- A module can be defined as another one of the interface: `module t = a::lib::v;` with `module v = shape;`. So a comparison follows both sides to the end (`Name_matching.follow`), and `t` is `shape`.
- What only `user` has is `Unknown` in a wrong `b` (`Unknown_names`), so `b::extra` is not reported either. If nothing is known of what `b` is defined as, as for `module b = #include "missing";`, that goes for every name that the interface does not declare (`Not_known`).
- `module s { ... }` in the `.clm` is a definition too. Its body starts from the instance that the `.clmi` has, and is what `s` is defined as. See the next section.
- What is still in `awaited_modules` at the end of the `.clm` has no definition:

```
error: missing definition of `s`, a module that the module's interface declares
    = in lib.clm
```

## A module in a module type is another one in each instance

```c
// main.clm
module a = #include "a";
module type Inner {
    type T;
    int f();
}
module type Outer { module inner : Inner; }
module x : Outer = a;
module y : Outer = a;
```

```c
// a.clm
module inner = #include "inner";
```

```c
// inner.clm
type T = int;
int f() { return 1; }
```

`x` and `y` are two instances of `Outer`. So `x::inner` and `y::inner` are two instances of `Inner` (`Instance`), and `x::inner::T` and `y::inner::T` are two types.

- In `Outer`, `inner` is one of the `undefined_modules`, as in a `.clmi`. If `Outer` had `module inner = #include "inner";`, that would be the same module in every instance.
- An alias in a module type of a module that it declares goes along. With `module again = inner;` in `Outer`, `x::again` is `x::inner`, and not the `inner` of `Outer`, which no module has. `instantiate_from` makes what is in a module type in the order in which it is written, and looks up what each alias stands for now.
- In `a`, `again` has to be the module that `inner` is matched with (`same_binding`). It is different for a parameter of a functor: see "In a parameter, an alias of a declared module is a module of its own".
- To compare `x` with `a`, `inner` in `x` has to be compared with `inner` in `a`. `pair_with` gives a list of these pairs, however deep they are, so that nothing after it has to go into a module:

| Path | In `Outer` | In `a` |
|---|---|---|
| | `Outer` | `a` |
| `inner` | the `inner` that has the type `Inner` | `inner.clm` |

The names, the types and the instances all go through this list. With an `f` that returns a `long` in `Inner`, the error names the place in `Outer`:

```
error: `inner::f` does not have the type that the module type gives it
    ┌─ main.clm:7:20
  7 │  module x : Outer = a;
    │                     ^ expected `long()`, found `int()`
```

## So is a module type in a module type

```c
// main.clm
module a = #include "a";
module type Ord { type Key; }
module type Outer {
    type T;
    module type In { T* get(); }
    module type Order = Ord;
}
module x : Outer = a;
```

```c
// a.clm
type T = int;
module type In { int* get(); }
module type Order { type Key; }
```

- `In` uses the `T` of `Outer`. So `x::In` is an instance of `In`, whose `get` returns an `x::T*`.
- `Order` is only a name for something from outside, which can't use `T`. `x::Order` is `Ord` itself. What `Outer` made has a higher index than what was there before it, and that tells the two apart (`Instance.is_made_in`).
- A name for `In` can be further inside, as in `module type Wrap { module type Alias = In; }` in `Outer`. `Wrap` did not make `In`, but `Outer` did. So it is always the outermost module type, the one that is instantiated, that is asked. `x::Wrap::Alias` and `x::In` are then one instance.
- To accept `a`, each of its module types is compared with the one in `Outer`. The names must be the same on both sides (`Name_matching`). The types are for `Interface` ([check.md](check.md)).
- `pair_with` leaves them out, as no module has a `get` because of `In`. `pair_module_types` gives them, a list for each.

## A functor is a scope of its own in the file

```c
// main.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module cell(elem : Ord) {
    int checks = 0;
    bool holds(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b) == 0;
    }
}
```

The body of `cell` is read as a file is, with two things around it:

```
 the file          Ord, cell
   parameters      elem, an instance of Ord
     the body      checks, holds
```

- A name is looked for from the inside out, as in a module type. So the body sees the names of the file, also those below it.
- The parameters are not among what the functor declares. OCaml has them apart too: a module in the body can have the name of a parameter, and hides it.
- `elem` is an instance of `Ord`, made as for `module s : Ord = a;`, but there is no `a` to compare it with. What is in it has the owner `Parameter`, with the path `["elem"]` and the functor, and what is in the body has `Functor`.
- The module type of a parameter sees the parameters before it, as in `module map(elem : Ord, table : Table<Key = elem::Key>)`. Two parameters cannot have one name.
- What the body declares without a body or a value has to be defined in it, as in a `.clm`.

`written` keeps the parameters and the body (`Functor_header`), and `written_functor` puts the scopes together for the phases that come after.

## What a functor makes is an instance of its body

```c
// main.clm
module int_ord = #include "int_ord";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;
    module own : Ord = elem;
    module order = elem;
}

module a = cell(int_ord);
module b = cell(int_ord);
```

`a` is made from what `cell` declares, much as `module s : Ord = int_ord;` is made from `Ord` (`Instance.apply`). The arguments take the place of the parameters:

| In `cell` | In `a` |
|---|---|
| `Cell` | the symbol of `Cell`, with the application `cell(int_ord)` |
| `checks` | a new symbol of `main` |
| `own` | a new instance of `Ord`, whose `Key` has the application too |
| `order` | a new module too, whose `Key` is `int` |

- Types are shared, and variables are not (`DESIGN.md`, "Each application has its own variables, and shares its types"). So `b::Cell` is equal to `a::Cell`, and `b::checks` is not equal to `a::checks`.
- An application (`Symbol.Application`) is a functor and its arguments. It does not say which file has it, so another file that applies `cell` to `int_ord` gets the same `Cell`.
- An argument is known by the module that it is, never by its name (`Argument`). See "An argument is known by how it is made".
- A body keeps the instance inside the functor that it is from. With a second `module own2 : Ord = elem;`, `a::own2::Key` is not `a::own::Key`.

That the argument has the names that the module type asks for is checked here. The types are compared in `Interface`, for which `written_application` keeps the parameters with their arguments.

An argument that the `.clmi` declares, and that the `.clm` defines further down, is not known to be the module that defines it yet. The two would make different types, so it is an error by whatever path, also through another file (`definition_below`). If its definition is wrong or missing, only that is reported.

### An application in a body has the arguments of the outer one put in it

```c
// int_ord.clm
type Key = int;
```

```c
// main.clm
module int_ord = #include "int_ord";

module type Any {
    type Key;
}

module cell(elem : Any) {
    type Cell = struct { elem::Key key; };
}

module row(elem : Any) {
    module first = cell(elem);
    type Row = struct { first::Cell cell; };
}

module a = row(int_ord);
module own = cell(int_ord);
```

In the body of `row`, `first` is made as `a` is, and its `Cell` has the application `cell(elem)`. In `a`, `first` is a module of the body like any other, so it is made again as an instance. Only its types are special: `cell(elem)` becomes `cell(int_ord)` (`application_inside` in `instance.ml`), and not a `cell(elem)` in a `row(int_ord)`. So `a::first::Cell` is equal to `own::Cell`.

- An argument that is a parameter is marked as one (`Symbol.Application.Parameter`), also a module in a parameter. That is what an outer application replaces. Another argument is the same in each.
- An argument that is an application, as `cell(reversed(elem))`, is gone through in the same way. One that is written in the body is known by its place there. See the next section.
- A functor that is applied in its own body is found here by its id, so that an alias from another file does not hide it (`own_functor`). A circle through the bodies of other files can't be seen from here. `Mono` reports it ([mono.md](mono.md), "The queue comes to an end").

### An argument is known by how it is made

```c
// main.clm
module type Any {
    type Key;
}

module cell(elem : Any) {
    type Cell = struct { elem::Key key; };
}

module again(elem : Any) {
    type Key = elem::Key;
}

module row(elem : Any) {
    module same = again(elem);                    // made by an application
    module hidden : Any<Key = elem::Key> = elem;  // a new module, as it has a module type

    module cells = cell(same);
    module others = cell(hidden);
}

module ints {
    type Key = int;
}

module a = row(ints);
module b = row(ints);
module c = again(ints);

module by_c = cell(c);

a::cells::Cell first(b::cells::Cell cell) {
    return cell; // fine: both are `cell(again(ints))::Cell`
}

a::cells::Cell second(by_c::Cell cell) {
    return cell; // fine: this one too
}

a::others::Cell third(b::others::Cell cell) {
    return cell; // fine: both are `cell(row(ints)::hidden)::Cell`
}
```

`a::same`, `b::same` and `c` are three instances, each with variables of its own. If an argument was the instance, the `Cell`s would be three types. So `Symbol.Application.identity` says how the module is made:

| Argument | Its identity | In a message, without the file |
|---|---|---|
| `same`, in the body of `row` | `Made_by` `again(elem)` | `cell(again(elem))` |
| `a::same`, `b::same` and `c` | `Made_by` `again(ints)` | `cell(again(ints))` |
| `hidden`, in the body of `row` | `Module`: the instance of the body, in `Body_of row` | `cell(row::hidden)` |
| `a::hidden` and `b::hidden` | `Module`: the same instance, in `Application row(ints)` | `cell(row(ints)::hidden)` |
| `module s : Any = c;` in the file | `Module`: the instance `s`, in `File_top` | `cell(s)` |

- `Symbol.Application.inside` makes the second row from the first, and the fourth from the third. It puts the arguments of the outer application in, and that application in the place of `Body_of row`, as it does for a functor in a functor (the next section).
- An instance that an application makes has the application in it, and which body of the functor it is from (`applied` in `Module_contents`). `Argument.of_module` reads the identity from that. The whole body gives `Made_by`, and a module in it gives `Module`.
- `module inside = elem;` in a body is a module of its own, as it can show less than the argument (`DESIGN.md`, "A second name for a parameter is not an alias"). So it is known by its place, as `hidden` is.
- A functor of a parameter, as `c::reversed`, becomes the one that is given for it, also in an argument: `cell(c::reversed(elem))` is `cell(coll::reversed(ints))` in the end. So `inside` takes the functors too (`functor_`).

The names go the other way. `a::cells` has to call the functions of `a::same`, so an instance keeps which module each parameter really is (`given_arguments` in `becomes`), and what each name of the body has become (`names`). [mono.md](mono.md) uses the first to fill in the code.

An application can be in another one many times. After `module m1 = f(m0, m0);` and `module m2 = f(m1, m1);`, the argument `m1` is twice in `m2`, and `m0` four times. So nothing goes through an application as if it was written out: see [performance.md](../performance.md).

### A functor in a functor knows which application it is from

```c
// int_ord.clm
type Key = int;
```

```c
// long_ord.clm
type Key = long;
```

```c
// main.clm
module int_ord = #include "int_ord";
module long_ord = #include "long_ord";

module type Ord {
    type Key;
}

module sorted(elem : Ord) {
    type Set = struct { elem::Key last; };
}

module outer(elem : Ord) {
    module keys = sorted(elem);

    module inner(other : Ord) {
        module mine = keys;
        type Entry = struct { mine::Set set; other::Key key; };
    }
}

module a = outer(int_ord);
module p = a::inner(long_ord);
```

What `inner` declares was read once, with the names of the body of `outer` in it. So `mine` is the `keys` of `outer`, and has to become `a::keys` in `p`. The entry for `inner` in `a` therefore has more than the one in `outer`:

| | `inner` in the body of `outer` | `a::inner` |
|---|---|---|
| `functor_.written_in` | `Body_of outer` | `Application outer(int_ord)` |
| `around` | nothing | the application that made `a`, and what each module of the body became: `elem` is `int_ord`, `keys` is `a::keys` |

`bound_inside` in `instance.ml` makes the second from the first when `a` is made. `Instance.apply` starts from `around` for `p`, and adds `other`, which is `long_ord`.

- `Entry` has the application `outer(int_ord)::inner(long_ord)`. The one around the functor is a part of the application, so two of them are equal only if the arguments of both functors are.
- `written_in` says which types a functor makes, and `around` which module it is from. For `module b = outer(int_ord);`, `b::inner` has the same `written_in`, and another `around`. `same_functor` compares both, as `b::inner` uses the variables of `b`.
- A body can name such a functor too, as in `module map(e : Ord) { module k = outer(e); module f = k::inner; }`. Then `around` has names of the body of `map`. It is moved into the module that `map` makes, as everything in there is (`moved_inside`). This also adds what the body of `map` became, as `k` did not have that yet.
- Every functor in the bodies is found by `written_functors`, at any depth. A later phase goes through that list, and not through the bodies.

## The body of a functor starts from its module type

```c
// coll.clm
module type Ord {
    type Key;
}

module type CellOf {
    type Key;
    type Cell;
    type Pair = struct { Key* key; Cell* cell; };
    bool holds(Pair* pair);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
    type Key = elem::Key;
    type Cell = struct { int count; };
    int checks = 0;

    bool holds(Pair* pair) {
        checks++;
        return pair.cell.count > 0;
    }
}
```

`cell` is to `CellOf` what a `.clm` is to its `.clmi`. So the body is read in the same way (`with_modules_of`, `definitions_owed`): `Pair` is there from the start, and `Cell` and `holds` have to be defined.

There is one difference. For users of a `.clmi`, its `Cell` and that of the `.clm` are never seen in one file. Here they are: in `coll.clm`, `Cell` is a struct inside the body, and hidden in what `cell` makes. So there are two instances of the module type (`functor_ascription`):

| | `inherited` | `result` |
|---|---|---|
| who sees it | the body | whoever applies `cell` |
| `Pair` | a type of the body | a type of its own |
| `Key`, `Cell` | not there: the body defines them | abstract, `Key` is `elem::Key` |
| `checks` | the body declares it | not there |

- `result` is compared with the body as `s` is with `a` in `module s : S = a;` (`matched_instance`). What is missing or of another kind is found here, and the types are compared in `Interface`.
- That is done again at the end of the file, as for any other module. The file therefore keeps which module each one in the body is (`after`). Without that, the `inner` of `module s : { module inner = t; };` in `S` would not be the `t` of the body.
- A type that is given, as `Key` in `CellOf<Key = elem::Key>`, is not inherited, also if `CellOf` defines it. `given_types` says which those are. It is a part of the module type, so an alias of `CellOf<Key = int>` has it too.
- What the body leaves out is reported once. Then its name is unknown in the body, and so is an alias of it in the module type (`without_undefined`). Otherwise it could stand for something around the functor, such as a parameter called `order` where the module type has `module order : Ord;`, and the types would not match for no reason that a reader can see.
- The module type sees the parameters, and nothing of the body.

An application makes an instance of `result`, and nothing says that there is a `checks`. `Mono` finds that in the body, when it makes the code ([mono.md](mono.md)).

The alternative was one instance, with a mark on what is hidden. Then `Cell` would have to be a struct or abstract depending on who asks, in every phase that looks at a type.

## A module that is written in a file is read as the body of a functor is

```c
// main.clm
int limit = 3;

module counter {
    type Step = struct { int by; };
    int count = 0;

    bool full() { return count >= limit; }
}

int main() { return counter::full() ? 1 : 0; }
```

`counter` is like the body of a functor that has no parameters and is applied once, where it is written. So `read_body` reads both, and all that is said above of a body holds for this one: the names around it, the two times that its declarations are gone through, and what has to be defined in it.

| | the body of a functor | the body of a module |
|---|---|---|
| around it | the parameters, and around those the file | the file |
| owner of what it declares | `Functor cell` | `In_file ["counter"]` |
| what its name is | a functor, which makes modules | this module, with an instance of its own (`Module_body`) |
| what is written down | `Functor_header` | `Module_header` |
| its code | in each application | once, with the code of the file |

- The symbols are numbered with those of the file, so `count` and a `count` of the file are two. The owner is only for messages, for names in the C and for what an `extern` is.
- A module has its name from its `}` on, for the paths that are read in order. So `module again = counter;` inside `counter` finds nothing, and no module can contain itself. A function in there can say `counter::full`, as it sees the finished file.
- `bodies_of_file` gives the file and then each module in it, at any depth. `Resolve` and `Check` go through that list, and see no difference between a function of the file and one of `counter`. A module in a functor is in the list of the functor (`bodies_of_functor`).
- With a module type, as in `module counter : Counter { ... }`, there are the same two instances as for a functor (`inherited` and `result`, above). The body is compared with `result`, and `counter` is bound to that. Its owner is `Module ["counter"]`, as for `module counter : Counter = a;`, so `Mono` replaces `counter::full` with the function of the body, which is of `In_file ["counter"]`.
- A module type can declare a module: `module inner : Sized;`. The body then has it among its `awaited_modules`, and `module inner { ... }` in it starts from `Sized` (`body_of_declared`), and is what `inner` is defined as (`define_module`).
- So it is for a module that the `.clmi` declares by its module type and the `.clm` writes. There `counter` is the whole body, and those who include the file see the instance of the interface.
- `Interface` has to make the types of that body from those of the interface, while the types of the interface are found by asking the body. So it asks for what the `.clmi` says of `Step` (`declared_type`), and not for what `Step` is in this file. In a module type in a module type, the types of the inner one are first made without looking at the body (`to_define`).
- A path in the body that goes through `counter` finds the finished `counter` of the file. So it is what the users see, and its `Step` is another type than that of the body.
- A functor in it has `in_modules = ["counter"]` in its id (`Symbol.Application.functor_`), so its types have the path in messages and in C.
- It has a name in the file, and so `applies_functor` looks into its body: `clam` has to know from the source whether `clamc` makes a file for the applications.
- `included_modules` goes into the body, so an `#include` there is one of the file.

It can be in the body of a functor too:

```c
// main.clm
module type Any { type Key; }

module holds(elem : Any) {
    int calls = 0;

    module pair {
        type Pair = struct { elem::Key a; elem::Key b; };

        elem::Key first(Pair pair) {
            calls++;
            return pair.a;
        }
    }
}

module ints { type Key = int; }
module a = holds(ints);
module b = holds(ints);

int main() { return a::pair::first({ 0, 1 }); }
```

- `pair` is one of the modules that an application makes again, as a `module s : S = elem;` in the body is (`nested_in_order` in `Instance`). So `a::pair::Pair` and `b::pair::Pair` are one type, and `first` is another function in each, which counts in its own `calls`.
- Its owner is `Functor` with the path `["pair"]`. A `module s : S = elem;` has such an owner too, but what is in that one stands for something else. `declared` tells them apart: `By_body` for `pair`, and `By_module_type` for `s`.

The alternative was to have it as a file of its own, with an id like that of `counter.clm`. Then each phase would need the file and its modules at once, as a type of either can use the other.

## A functor of the interface is defined by another functor

```c
// coll.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Key;
    type Cell;
    type Pair = struct { Cell* first; Cell* second; };
    Cell* only();
}

module cell(elem : Ord) : CellOf<Key = elem::Key>;
```
```c
// coll.clm
module cell(e : { type Key; }) {
    type Key = e::Key;
    type Cell = struct { int count; };
    Cell the_only = {};
    Cell* only() { return &the_only; }
}
```

The interface makes all that a user needs (`functor_without_body`): an instance `elem` of `Ord`, and an instance `declared` of `CellOf<Key = elem::Key>`. An application replaces `elem` in `declared`.

`coll.clm` reads the definition as it reads any functor (`functor_of_interface`), with parameters and a body of its own. It can ask for less in `e`, and show more:

| In `coll.clm` | What it is |
|---|---|
| the functor `cell` | one with the id of the interface's, as `cell(int_ord)::Cell` is one type in all files |
| the parameter `e` | an instance of its own module type |
| what the body starts from | an instance of `declared`, with `e` in the place of `elem` (`body_from_interface`). So `Pair` is there |
| what an application shows | the body, or the module type that is written after the parameters |
| `defines` | what has to be compared, below |

The two are compared as an application would be, in two steps:

```
 elem  is an argument for  e            compare_parameters
                                        e::Key is elem::Key from here on
 the result, for elem,  is a  declared  functor_definition
```

- The first step is the reason that `e` can ask for less and not for more: `has_all_of` looks for each name of `e` in `elem`.
- Here only names and kinds are compared. The types are for `Interface`, which gets both steps in a `functor_definition`: `arguments`, `declared` and `shown` ([check.md](check.md)).
- If a name is missing, `defines` is `None` and the functor stays as it is declared, so its applications are not errors too.
- With a module type of its own, the body starts from that and not from `declared`, as a body has one module type to inherit from.
- The id of a functor is the file and the offset of its declaration (`Symbol.Application.functor_`). It says which of the two files, as `coll.clm` can have a functor of its own at the offset that `cell` has in `coll.clmi`.
- `cell` waits for its definition as `module s : S;` does (`awaited_modules`), and with it each alias of it in the interface.

The alternative was to have one `elem` for both files, and `e` as a name for it. Nothing would have to be translated, but `e` could then not have less than `elem`.

## A name for a parameter is a module of its own

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
int secret() { return 7; }
```
```c
// main.clm
module int_ord = #include "int_ord";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    module order = elem;
    module again = order;
}

module a = cell(int_ord);
```

A name stands for a module, and for what may be seen of it. An application says which module `elem` is, and does not change what is seen. So `order` has two parts:

| | `elem` | `order` | `a::order` |
|---|---|---|---|
| which module | the parameter | one of its own | one of its own |
| `Key` | `elem::Key` | `elem::Key` | `int_ord::Key` |
| `compare` | `elem::compare` | `elem::compare` | `int_ord::compare` |
| `secret` | not there | not there | not there |

`name_parameter` makes `order` with `Instance.of_parameter`: a module with an instance id of its own, whose names have the symbols of `elem`. Then `Instance.apply` replaces each symbol of `elem` by the one that `int_ord` has for that name.

- If `order` were `elem` itself, `Instance.apply` would put the whole of `int_ord` in its place, and `a::order::secret` would be there.
- No later phase has to know about it. `order::Key` is `elem::Key`, and not a second type that has to be matched with it. For the same reason, `a::order` is left out of the `pairs` of the application, which are what the application makes. It is in `named_parameters`, for the language server.
- The owner of a module says that it is of a parameter. So a module in one, as `elem::inner`, is treated the same way.
- Only a module that the parameter declares is its own (`is_declared_there`). With `b : e::In`, where `In` has `module o = order;`, `b::o` is `e::order`, whose owner is the parameter `e`. But `In` binds `o`, so `module again = b::o;` is an alias.
- In a module type, the start of the path decides (`starts_at_parameter`), as in OCaml. `b::o` is an error there, and `k::o` is not, after `module k : e::In = b;`.
- Both rules need to know where a name comes from that a `using` brings in. So a `using` keeps the module that it takes names from (`source`).
- `again` is a name for `order`, which is a module of the body. So it is an alias, and `a::again` is `a::order`.

In a module type, `module order = elem;` is an error (`alias_in_module_type`). A module type that a parameter has can still have an alias in it:

```c
module type Any { type Key; }
module type Holds {
    module order : Any;
    module type In { module o = order; }
}
module pair(e : Holds, b : e::In) { }
```

The `o` of `b` has to be the `order` that is given for `e`. So `matched_arguments` compares each argument with those before it in the place of their parameters.

A mistake in an argument's file is reported there. If the parameter asks for what is wrong, a module that is not found or a functor with a wrong parameter, there is no application either, and nothing more is said (`has_unknown_module`).

## In a parameter, an alias of a declared module is a module of its own

```c
module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
    module again = order;
    module type In { module o = again; }
}

module use(e : Holds, b : e::In) {
    int f(e::order::Key key) { return e::again::rank(key) + b::o::rank(key); }
}

module s : Holds = #include "h";
```

What `again` is depends on what the module type is used for (`Instance.aliases`):

| Instance of `Holds` | `again` in it | Its `Key` | Its `rank` |
|---|---|---|---|
| `e`, a parameter | a module of its own | `e::order::Key` | a new symbol |
| `s`, or what a functor makes | `s::order` itself | `s::order::Key` | `s::order::rank` |
| `Holds<...>`, a module type | another name for its `order` | the one of `order` | the one of `order` |

So a module type has to keep that `again` is a second name. If its entry were `order` itself, the `o` of `In` could not be told from an alias of `order`, and `b::o` would be the wrong module. `Instance.alias` makes a copy of `order` for `again`, with the same symbols and an instance id of its own. `alias_of` leads back to `order`.

- Two modules are compared by what they are an alias of (`aliased`), so everywhere else `again` is `order`.
- For `e`, `again` is one of the `undefined_modules` of the instance, though not of `Holds`. So `pair_with` compares it with the `again` of an argument, and no other phase has to know of it. `pair_instance` pairs a module type with an instance by what the instance has.
- `e::order::Key` is then compared twice, and stands for two types of the argument. They have to be one type (`Matching.match_abstract`). `order` is written first, so the error is at `again`.
- For a functor of a `.clmi`, the module type that the `.clm` writes for a parameter is compared with the one that is written in the `.clmi`, and not with the parameter there, whose `again` is a module of its own (`declared_parameter`).
- An alias from outside of the module type, as `module o = x;`, has such a copy too. For `module p = o;` beside it, `p` is a module of its own in a parameter, and `o` is not. So an alias also keeps the module that its path starts at (`alias.start`), which for `module q = o::inner;` is `o`. `follow` in `instance.ml` says whether that is in the instance.
- The copy of a file has the functions of the file, but shares the modules inside it (`shares_modules`). It is made once for each such alias, and a file can include many others.

## A functor has a name among the modules, and is no module

A name for a module is `Plain` or a `Functor`. It can get another name with `module pick = cell;`, and be brought in by a `using`. A path cannot go through it, as each application will have a `checks` of its own:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module cell(elem : Ord) { int checks = 0; }
int f() { return cell::checks; }
```

```
error: expected a module, found the functor `cell`
    ┌─ main.clm:6:18
  6 │  int f() { return cell::checks; }
    │                   ^^^^ functor, not a module
    = note: `cell` makes a module when it is applied to its arguments
```

## A functor that another one defines applies it to its parameters

```c
// lib.clmi
module type Any { type Key; }
module keep(elem : Any) : Any<Key = elem::Key>;
```
```c
// impl.clm
module type Any { type Key; }
module keep(e : Any) { type Key = e::Key; }
```
```c
// lib.clm
module impl = #include "impl";
module keep = impl::keep;
```

`define_by_another` treats the last line as this, which could not be written, as `lib.clm` has no name for what is made:

```
module keep(elem : Any) {
    module made = impl::keep(elem);      the `application` of a `defined_by_another`
    type Key = made::Key;                `keep::Key` stands for it
}
```

- The parameters are compared first, each with those before it in the place of its own (`compare_parameter`, and `parameter_differences` in `name_matching.ml` for a functor in a module type). Here `elem` is an argument that is right for `e`. This is what a definition with a body does as well.
- `impl::keep(elem)` is made as any application is. It has the owner that the body of `keep` has, and `Interface` compares it with what the `.clmi` declares.
- `defined_by_others` keeps it, by the functor that it defines. Every later phase has an application in the body of `lib::keep` to work with, and `Mono` needs no other rule.
- In `lib.clm`, the name `keep` is bound to `impl::keep` from here on. A type of `lib::keep(int_ord)` that comes from a file which was included is found through the application (`Defined_functors`).
- A functor that is defined as itself in one file is found by `is_defined_as`. `Mono` finds a circle through several files, with that of applications.

The same is done for a functor that a module type declares (`define_functors_in`):

```c
// sigs.clm
module type Any { type Key; }

module type Keeps { module keep(elem : Any) : Any<Key = elem::Key>; }
```
```c
// main.clm
module sigs = #include "sigs";
module impl = #include "impl";
module c : sigs::Keeps = impl;
```

- `c` is an instance of `Keeps`, so `c::keep` gets an id of its own, with new parameters and a new result (`functor_from` in `instance.ml`). A functor is known by where it is written, or by the instance that it is in (`Symbol.Application.functor_place`).
- `c::keep` is then defined as `impl::keep`, with the application that is shown above.
- `c::keep` can use the types that `Keeps` declares around it. For this one comparison they are those of `impl`, though they are abstract for everybody else. `Interface.match_all` keeps what each module with a module type stands for.
- Two module types that have to be the same are compared with their functors in them, and nothing can be more or less there (`Exactly`).

The alternative was a table from one functor to another, with the names of the parameters and of the results on both sides. `Mono` would have had to follow it wherever it looks at a functor.

## What a parameter's functor makes is made again with the one of the argument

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

`c` is an instance of `Boxes`, so `c::boxed` is a functor of its own (`Declared_in_parameter`). In the body, `ints` is an application of it like any other, with what `Boxes` says. `a` is made in these steps (`Instance.apply`):

1. `impl` is compared with `Boxes`. For `c::boxed` this makes the application `impl::boxed(elem)`, as for a `module c : sigs::Boxes = impl;`. The application keeps it (`given_functors`), and `Mono` needs it.
2. The body is copied. At `ints`, which `c::boxed` has made, `impl::boxed` is applied to `int_key` instead of copying (`apply_again`). So `a::ints::Box` is the `Box` of `impl::boxed(int_key)`.
3. The result of that has `calls` too. `a::ints` shows only what the `ints` of the body has (`showing_only`), and keeps the rest in `whole`: a type that it shows can use one that it hides, and a second application around this one needs all of it. A module type in it can have an alias of `ints` or of a module in there, and then shows no more of that either (`module_type_only_shown`).
4. `a::again` is a functor of its own (`shown_functors`), with the parameter and the names of `c::boxed`. It is defined as `impl::boxed(elem)`, so what it makes has the types of `impl::boxed`.

- If the argument is itself a parameter, as `use(d)` in the body of `outer(d : sigs::Boxes)`, step 2 applies `d::boxed`. The application of `outer` then does all of this again, with the module that is given for `d`.
- `pairs` has only what the application itself makes. The modules of step 2 are in `by_functors_of_parameters`, as their types belong to another application.
- A module that `impl::boxed` only has a name for, as with `module key = int_key;` in it, is not made by the application (`is_made_with`), so its functions stay those of `int_key`.

The alternative was to give `a::ints` the types of `c::boxed(int_key)` with `c` replaced, and to have each later phase look up what they are. Then `a::ints::Box` and `impl::boxed(int_key)::Box` would be two types, and OCaml has one.

### A functor in what it makes is that of the argument's module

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

In `use`, `a::inner` is the functor that `m::outer` declares in what it makes, seen from the module `a`. What is given for it depends on that module, so `m::outer` and `a::inner` are looked up in two ways (`functor_given`):

| In the body | What is given in `u` | Where it is found |
|---|---|---|
| `m::outer` | `impl::outer` | among the functors that are given for those of `m` |
| `a::inner` | the `inner` of `impl::outer(int_key)` | by its name in what `a` has become, with all that it hides |

- The body keeps for each module that a functor makes which module that functor is in, and its arguments (`applied_as`). So `apply_again` can apply the `inner` of `u::a`, and not one of `use`.
- In the body of a functor, a module has two ids. `module_` is the one that it has among all that is made there, and `made` is the one that `Mono` knows it by.
- `u::again` is a functor of its own, as `u::a::inner` is one. Both are in `shown_functors`, by the functor and the module that it is in: with a second `module a2 = m::outer(k);`, `a::inner` and `a2::inner` are two.
- If `m::outer` itself gets a name, as `module wide = m::outer;`, then `u::wide` makes modules with an `inner`. That one is made with `u::wide` and kept in it (`inside`), as each application of `u::wide` has to find it.
- The types of a parameter of `a::inner` can use `elem`, as in `module inner(other : Any<Key = elem::Key>) : Any;`. There, `elem` is `k`. So `in_module` has the parameters as the body sees them, between those of `Makes` and those of `u::again`.

A `module c : sigs::Makes = impl;` defines both functors, each by an application (`functors_defined_as`):

```
c::outer              impl::outer(elem)
c::outer::inner       impl::outer(elem)::inner(other)
```

The outer one comes first, as `other` and `Pair` can use what is known of it. `Interface` compares them in the same order, and keeps what is known inside each (`know_inside`).

## A mistake is reported once

A name whose declaration was reported, such as a module whose file is not found, is bound to `Unknown`. Using it is not a second error. So is the name of a function, a variable or a constant whose specifiers cannot be together, as in `static extern int n;` (`declare_checked`): whether it is `extern` is not known, so it is not compared with an interface or a module type.

When a module that is opened whole was not found, a name that is not in scope is not reported, as it could have been in that module. This program has one error, for `gone`:

```c
module gone = #include "gone";
using module gone;
int f() { return anything(gone::x); }
```

```
error: cannot find `gone.clmi` or `gone.clm`
    ┌─ main.clm:1:15
  1 │  module gone = #include "gone";
    │                ^^^^^^^^^^^^^^^ module not found
```

## Not implemented

What is still to come ([architecture.md](architecture.md), "Order of work") is reported by `Diagnostic.not_implemented`. `alignas` is not looked at, here or in `Resolve`: `Interface` and `Check` report it. What is wrong with an attribute is reported by [lib/attributes](../../lib/attributes/attributes.mli), which goes through the file once ([attributes.md](attributes.md)).

An application in a module type or in a `.clmi` is an error. `Mono` makes the code of all others ([mono.md](mono.md)).

## Where to look

1. `lib/symbol/symbol.mli`: what a symbol is, with `body_id.mli`, `instance_id.mli` and `owner.mli` beside it.
2. `lib/modules/modules_intf.ml`: what the other phases use, and how a path is looked up. `modules.mli` only includes it.
3. `module_contents.mli`: what a module has, with an example.
4. `declarations` in `modules.ml`: the two passes.
5. `declare` there: what becomes of a declaration, whether it is new, completes one of the interface or clashes. `record` there also notes the name for an editor, with its symbol.
6. `path_lookup.mli`: what a path stands for, with `first_named.mli` for the paths that see only what is above them, and `using_names.mli` for what a `using` brings in.
7. `instance.mli` and `name_matching.mli`: how a module gets a module type.
8. `functor_` in `modules.ml`: the scopes of a functor, with `read_body` and `inherit_from` for one with a module type. `functor_without_body` and `functor_of_interface` are for one that a `.clmi` declares, and `define_by_another` is for one that another functor defines.
9. `apply_functor` there, and `apply` in `instance.mli`: what an application makes.
10. `include_` in `lib/driver/driver.ml`: how the files are found.
