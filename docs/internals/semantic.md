# Semantic

`lib/semantic` answers questions about the files of a program: which name is at an offset, what it stands for, where that is declared and defined, what it is as a line of Clam, and which other names are the same thing. It speaks in the terms of the compiler: paths, offsets and spans in bytes (`Source.Offset.t`, `Source.Span.t`), symbols, modules and members. It knows nothing of an editor, of lines and columns, or of the Language Server Protocol, and its `dune` file has none of `linol`, `eio` or `lsp`.

The language server ([lsp.md](lsp.md)) is one client of it. It turns the line and character that an editor sends into an offset, asks `Semantic`, and turns the places that come back into locations of the protocol. `clam-scip`, which writes every name of a project with what it stands for as an index of [SCIP](https://github.com/sourcegraph/scip), is another (see "An index of SCIP").

```
editor          lib/lsp                       lib/semantic
--------------  ----------------------------  ---------------------------------
line, char  ->  Text_pos.offset           ->  Definition.at goal workspace
                                                path offset
                                          <-  a path, its text, a span
location    <-  Document.uri_of,
                Text_pos.range span
```

## The queries

A client makes a `Workspace` and asks it about the name at an offset of a file:

| Query | What it gives |
|---|---|
| `Summary.at workspace path offset` | the span of the name, and what it stands for as Clam: `int sum(Point*)` |
| `Summary.of_referent workspace analysis referent` | what a referent stands for as Clam, without a name at an offset |
| `Definition.at Declaration workspace path offset` | where the name is declared: each place as a path, the text of that file, and the span of the name there |
| `Definition.at Definition workspace path offset` | where it is defined, in the same form |
| `References.in_file workspace path offset` | the spans of the names in that file that are the same thing |
| `References.in_workspace workspace ~include_declaration path offset` | those names in every file of the workspace, by file |
| `Identity.of_referent workspace analysis referent` | what a referent is, in a form that `Identity.same` compares, also with a name of another file |
| `Name.at analysis offset` | the name at the offset, and what it stands for (below) |
| `Occurrences.in_file workspace path` | every name in the file, with what it stands for, its role and its moniker |
| `Name_kinds.in_file workspace path` | every name in the file whose kind is known, with the kind: a function, a parameter, a module, and so on |
| `Completion.at workspace path offset` | the names that can be written at the offset, after the `::` of a path or the `.` or `->` of a value, and the word that they replace |
| `Rename.prepare workspace path offset` | the span of the name at the offset, or why a rename of it is refused, as far as that name and its file show |
| `Rename.at workspace path offset ~new_name` | the names that a rename of the name at the offset to `new_name` changes, in every file, or why it is refused |

With the three files of the next section open (`shape_interface`, `shape` and `main` are their texts), this goes to the definition of `sum` in `shape::sum`, at the offset 100 of `main.clm`:

```ocaml
let workspace =
  Semantic.Workspace.make
    ~header_cache:(C_headers.Cache.create ())
    ~folders:[] ~analysed:[]
    [
      { path = Path.of_string "shape.clmi"; text = shape_interface };
      { path = Path.of_string "shape.clm"; text = shape };
      { path = Path.of_string "main.clm"; text = main };
    ]

let () =
  Semantic.Definition.at Definition workspace
    (Path.of_string "main.clm")
    (Source.Offset.of_int 100 (* `sum` in `shape::sum` *))
  |> List.iter (fun ({ path; span; _ } : Semantic.Definition.target) ->
      Format.printf "%a %a@." Path.pp path Source.Span.pp span)
```

It prints, as `lib/semantic/test/queries_test.ml` checks:

```
shape.clm 4..7
```

### A workspace is what the queries read

`Workspace` is the only module here that reads files. It is made from the files that the client has open, with their text, saved or not, the folders of the workspace, and the cache of C headers. A query reads only through it:

| What a query needs | Where it comes from |
|---|---|
| the check of a file (`analysis`) | `Driver.analyse`, with the open files, once |
| the `.clm` beside a `.clmi` (`implementation`) | the same, when a definition is asked for |
| the modules of the workspace (`module_files`) | the open files, then the folders on disk, without `_build` and hidden directories |
| the text of a C header (`header_text`) | the disk, once |

A workspace remembers what it found for as long as it lives: each check, by the canonical path of the file, what the files of each check declare (`Check_index`), and the modules under the folders, which it lists the first time a query asks. So it stands for one state of the files. The language server makes one for each request, with the check of the file of the request (`~analysed`), so that this is not made again. A client that does not change the files, as an indexer, can keep one for all its questions.

A query takes a path and not a check, so that the check comes from the workspace, and two queries that need the same file check it once.

## One name through `Name.at`

These are three files:

```c
// shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
```

```c
// shape.clm
int sum(Point* p) {
    return p.x + p.y;
}
```

```c
// main.clm
module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
```

`Driver.analyse` checks `main.clm` and gives a `Driver.analysis`. The `sum` in `shape::sum` starts at the byte 100 of `main.clm`. `Name.at analysis 100` goes:

```
  offset 100
         |   Cst.Node.token_at_offset
         v
  the token `sum`, 100..103
         |   did a phase note a name at 100..103?   yes: `Resolve`, when it
         |                                          looked up `shape::sum`
         |   (Named.at, in the table of the file)   it is the function `sum`
         v
  { span = 100..103; referent = Symbol sum#1 }
```

A `Name.t` is a name in the text, its `span`, its `referent`, which is what it stands for (`Named.referent`, in `lib/named`): a symbol, a module, a functor, a module type or a member, and its `site`, which says whether the name declares that. The test in `lib/semantic/test/name_test.ml` asks `Name.at` at the start of each mark of this fixture, or at its `|`, and checks that it finds the name under the mark with the same tag:

```
//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape
//             ^^^^^^^^ include

int area(shape::Point* p) {
//              ^^^^^ Point
    auto copy = *p;
//       ^^^^ copy
//           | copy
    return shape::sum(p) + copy.x;
//  | return
//         ^^^^^ shape
//                ^^^ sum
//                              ^ x
}
```

What each tag stands for is printed:

```
shape: module shape
include: module shape, and no word
Point: symbol Point#0
copy: symbol copy#2
return: nothing
sum: symbol sum#1
x: member x, the 0 of its body
```

The `|` after `copy` is where an editor has the cursor behind a word that was just typed. `#include` stands for `shape`, but `Name.word_at` finds no word there.

`Name.spelled analysis "copy"` gives both names `copy`, each with the symbol `copy#2`.

`Name.all analysis` gives every name of the file, each token once for each thing that it stands for, in the order of the text. A word that is no name is not one of them, though `Name.at` finds a referent there: `#include`, and the other words of `module shape = #include "shape";`.

## Only names answer

The `::` of a path is no name, and stands for nothing. The cursor at its first byte is just after the name before it, which answers, as the `|` after `copy` above does. This is how rust-analyzer does it. In `name_test.ml`:

```
//- /shape.clmi
type Point = struct { int x; int y; };
//- /main.clm
module shape = #include "shape";

int area(shape::Point* p) { return p.x; }
//       ^^^^^ shape
//            | shape
//             | colon
```

```
shape: module shape
colon: nothing
```

A word that is no name but stands for something, as the `;` of `module s : Ord;`, which stands for `s`, gives way to a name that ends where it starts. So the cursor just after `Ord` gives `Ord`, and just after `Counter` in `module cell(elem : Ord) : Counter;` gives `Counter`. The `)` of `module cell(elem : Ord) { }` stands for `cell`, but the cursor there gives `Ord` too (`Name.token_at`).

Before, the `::` stood for the whole path, here `Point`. That came from finding the referent of the path from the syntax, at any token in it. Now each name of a path is noted by itself, and the `::` between them is not.

## The kind of name decides where its referent is found

`Name.at` answers from what the check found. The phases note what each name stands for while they resolve it, and `Name.at` only looks that up. Which phase noted it depends on the kind of name:

| The name is | Example | Found in |
|---|---|---|
| a name that a function declares | `copy` in `auto copy` | what `Resolve` noted (`Named.at`) |
| a name of one word that uses one | `copy` in `copy.x` | what `Resolve` noted (`Named.at`) |
| a name that is declared outside of a function | `area` | what `Modules` noted (`Named.at`) |
| a name in a path in a function or an initializer | `shape` and `sum` in `shape::sum` | what `Resolve` noted (`Named.at`) |
| a name in a path in a type or a constant outside of functions | `shape` and `Point` in `int area(shape::Point* p);` | what `Interface` noted (`Named.at`) |
| a name in the path of a module, or in a `using` | `coll` and `cell` in `module a = coll::cell(ints);` | what `Modules` noted (`Named.at`) |
| a name in the path of a module type | `Ord` in `module s : Ord = a;` | what `Modules` noted (`Named.at`) |
| what is given a type in one | `Key` in `Ord<Key = int>` | what `Modules` noted (`Named.at`) |
| the name that a module or a functor declares | `a` in `module a = coll::cell(ints);`, and `cell` and its parameter `elem` in `module cell(elem : Ord) { }` | what `Modules` noted (`Named.at`) |
| the name that a module type declares | `Ord` in `module type Ord { type Key; }` | what `Modules` noted (`Named.at`) |
| a member or a case that is used | `x` in `copy.x`, `.x = 1` and `case .number(n):` | what the check noted (`Named.at`) |
| a member or a case that is declared | `x` in `struct { int x; }` | what `Interface`, or the check for a body in a function, noted (`Named.at`) |

In `module shape = #include "shape";` every word stands for the module. In `module m = a::b;` and `module m = f(a::b);` each name in a path stands for what `Modules` noted that it names, or for nothing, and every other word for what the name `m` was noted as, but not what is in its module type. This is the one answer that looks at the syntax: it finds the declaration around the word, and asks the table what its name is. A functor is a referent of its own (`Named.Functor`), as it is no module, and `Modules` notes its name where it declares it, as for a module. One that a `.clmi` declares is written there and in the `.clm`, with one id, so the table of the first has its declaration and that of the second its definition. One that a module type declares has an id for each module or parameter with that module type, and `Instances.functor_declared_as` goes back to what is written.

## A name is looked up from the innermost body around it

The names of a path are looked up from the innermost body that the name is in: that of a functor, of a `module m { ... }`, or the file. So `elem` in `module copy = elem;` below stands for `outer::elem`, and not for the module of `a.clm`:

```c
// a.clm
type Key = char;
```

```c
// main.clm
module elem = #include "a";

module outer {
    module elem {
        type Key = int;
    }

    module copy = elem; // `outer::elem`
}
```

The phases look each path up where they read it, so they have that body at hand. So do they for the names that modules and module types declare: `Modules` notes each where it declares it, in the body that it is reading.

## A member is what the check found from the type

Which `x` the `x` of `copy.x` is depends on the type of `copy`, which only the check knows. So the phases note what each name of a member or a case stands for, while they resolve it: the body that has it and its index there (`Named.member`).

```c
type Point = struct {
    int x; // the member 0 of the body at offset 13
    struct {
        int depth; // the member 0 of the inner body, not of `Point`
    };
};

int sum(Point p) {
    Point copy = { .x = 1, .depth = 2 }; // `x` and `depth` are noted here
    return p.x + copy.x + p.depth;       // and here
}
```

| the name | who notes it | where |
|---|---|---|
| `x` and `depth` in the struct | `Interface.Elaborate`, when it reads the members of a body | the `noted` that `Interface.read` gives beside the interface |
| the same in a struct in a function | the same, through the check's `State.elaborate` | `Typed.t.names` |
| `x` and `depth` in the function | the check, when it finds the member (`State.name_member`) | `Typed.t.names` |

Each phase conses what it notes onto a list. The driver keeps the list of each file that it reads, the root and each interface, and makes a table of it (`Driver.file.named`, a `Named.t`) only when that is forced. So a compile pays a cons for each name, and an editor sorts the names of a file once, the first time that it asks. `Name.at` asks the table of the root at the start of the token (`Named.at`), which is then a binary search.

A member of an anonymous struct is one of that struct, as `depth` above, so its name is found in the inner body. A name in a function that the check stopped in before it reached the name stands for nothing.

## What a function declares is noted where `Resolve` declares it

`Resolve` gives a symbol to each parameter, variable, type and enumerator that a function declares, and finds it again at each name of one word that uses it. It notes both, with the symbol, on a list of its own (`Resolve.names`):

```c
type Point = struct { int x; int y; };

int sum(Point p) {       // `p` declares the parameter
    auto copy = p;       // `copy` declares the variable, and `p` uses the parameter
    return copy.x;       // `copy` uses the variable
}
```

The driver joins that list to those of the check and of `Interface` for the root, so the table of the root has these names too. Going to the declaration of `copy` in `copy.x` is then two lookups in it: `Named.at` at the offset gives the variable, and `Named.places` gives the name that declares it, with where it is written: in a function. A symbol that the root declares in a function is a local of the file, for `Occurrences`. A `.clmi` has functions only if they are `constexpr`, and those are checked when it is read. So their names come from there, also if that was done before and the file is in the store (`names_in_constexpr` in `driver.ml`).

The type of such a name, for a summary, is in the map that the check keeps of them as it goes (`Driver.analysis.locals`), and the value of a `constexpr` constant or an enumerator in another (`Driver.analysis.constants`). Nothing is found again from the syntax or the typed tree.

## What is declared outside of functions is noted where `Modules` declares it

`Modules` gives a symbol to each function, variable, type and enumerator that a file declares outside of functions, and notes the name with the symbol (see [modules.md](modules.md), "Each name that declares a symbol is noted beside the module"). A `.clmi` and its `.clm` are two files, with a table each:

```c
// shape.clmi
int sum(int a, int b); // `sum`, 4..7, declares sum#0, in a module
```

```c
// shape.clm
int sum(int a, int b) { return a + b; } // `sum`, 4..7, declares sum#0 again
```

```c
// main.clm
module shape = #include "shape";

int twice(int a) { return shape::sum(a, a); } // `sum` is sum#0 of `shape`
```

To check `main.clm`, the driver reads `shape.clmi`, so the table of `shape.clmi` has its `sum`. Going to the declaration of the `sum` of `shape::sum` asks the interfaces first (`Check_index.declared`, which asks `Named.places` of each file), and finds 4..7 of `shape.clmi`. Going to its definition checks `shape.clm` (`Workspace.implementation`), whose table has the same symbol at 4..7, as the symbols of a module are the same each time it is read. A function that one file declares and then defines has two places there, in the order of the text, and its definition is the last.

Each declaration says where it is written (`Named.written_in`):

| written in | example | what it means |
|---|---|---|
| `In_function` | `auto copy = p;` | a local of the file, for `Occurrences` |
| `In_module` | `int sum(int a, int b);`, and what the body of a module or a functor declares | code, or a declaration of code |
| `In_module_type` | `int compare(Key a, Key b);` in `module type Ord { ... }` | no code: each module with the module type has its own |

A declaration outside of functions is in a module type if its symbol's owner is a `Module_type`, as every symbol in the braces of one has. A member is in a function, or where the owner of its body says.

## A path is noted by the phase that looks it up

`Modules.lookup` gives what the last name of a path stands for, and also each module that the path goes through on the way there (`Modules.looked_up`). The phase that looks the path up notes both, with the path. These are the files of "One name through `Name.at`", shortened:

```c
// shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
```

```c
// main.clm
module shape = #include "shape";

int area(shape::Point* p) {
    return shape::sum(p);
}
```

| the name | span | who looks it up | what it is noted as |
|---|---|---|---|
| `shape` in `shape::Point` | 43..48 | `Interface`, for the type of `area` | uses the module `shape` |
| `Point` | 50..55 | the same | uses `Point#0` |
| `shape` in `shape::sum` | 73..78 | `Resolve`, in the body of `area` | uses the module `shape` |
| `sum` | 80..83 | the same | uses `sum#1` |

The `::` at 48..50 and 78..80 is not noted, so it stands for nothing (see "Only names answer").

`Resolve` looks up the paths in functions and in the initializers outside of them, and `Interface` those in the types and constants outside of functions, also in module types and in the bodies of modules and functors. The initializer of a `constexpr` constant is looked up by both: `Interface` evaluates it, and `Resolve` finds its names again. So such a name is noted twice, at one offset with one referent, and `Named.of_names` keeps one.

A name that is not found is not noted, but the modules before it are: in `shape::missing`, `shape` still stands for the module. What is noted is a cons, and what the lookup gave, which it makes anyway: the token of each name, with what it stands for. The names are made from it when an editor asks (`Named.add_path`). The path itself is not kept, as a node of the tree keeps the nodes above it, and a compile would keep them all to its end.

A declaration that the compiler rejects, and skips, has its paths looked up by no phase, so its names stand for nothing: a generic type or function, which is not implemented, a type that a `.clm` defines again though its `.clmi` does, a type that the body of a module or a functor defines again though its module type does, and the body of a module in a `.clmi`. Before, they were found again from the syntax.

A name that answers now, and did not before, can be a local of the file, as `SIZE` in `type Four = int[s::SIZE * 2];` in a functor with a parameter `s`. It then gets a number (see "What only one file can name is numbered in that file"), so the locals after it in the file get other numbers than before.

### `Modules` notes the paths of modules and module types

`Modules` reads the paths of modules, as in `module a = coll::cell(ints);`, the path of the module of a `using`, and the paths of module types, as it builds the modules. It notes each as it looks it up, in the list where it notes what it declares (`Modules.noted_name`, and [modules.md](modules.md), "Modules and `using`s are read in order, and the rest is not"):

```c
// coll.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) : { type Cell = struct { elem::Key key; }; };
```

```c
// main.clm
module coll = #include "coll";

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module b = coll::cell(int_ord);
using module int_ord;
module s : coll::Ord<Key = int> = int_ord;
```

| the name | what it is noted as |
|---|---|
| `coll` in `coll::cell` | uses the module `coll` |
| `cell` | uses the functor `cell` |
| `int_ord` in `cell(int_ord)`, and in the `using` | uses the module `int_ord` |
| `coll` in `coll::Ord` | uses the module `coll` |
| `Ord` | uses the module type `Ord`, with what it declares |
| `Key` in `<Key = int>` | uses the `Key` of `Ord`, and not that of the instance that the refinement makes |
| `int_ord` after `=` | uses the module `int_ord` |

This is what the test "the paths of modules and module types" in `basics_test.ml` asks. `Named.add_noted_by_modules` makes the names when an editor asks, as `Named.add_path` does for the others.

These paths see only what is above them. So a name now answers as the compiler reads it, where `Name` used to look it up again in the finished body:

| the Clam | before | now |
|---|---|---|
| `module limit = limit;` in a functor whose parameter is `limit` | the module, declared at the alias itself | the parameter, declared there |
| `module base = sorted(e);` in a functor `sorted` in the body of a module that has another `sorted` | the functor that the path is in | the `sorted` of the module, which the compiler applies |
| `module v = vec;` above `module vec = #include "vec";` | the module `vec` | nothing: the error is `` `vec` is used before it is defined `` |
| `module inside = cell;` in the body of the functor `cell` | the functor | nothing: the error is ``cannot find module `cell` in this scope`` |

A path that is not looked up has no names that answer. These were answered from the syntax before:

- the arguments of an application that is rejected before they are compared: `f(ints, ints)` for a functor of one parameter, an application in a `.clmi` or in a module type, in the body of the functor itself, of a module, or of a functor that is not found. The path of the functor still answers;
- the module types of the parameters of a functor that is rejected: one with a body in a `.clmi` or in a module type, or one without a body in a `.clm`;
- the paths in a `switch` of modules, and in `sizeof(m::T)` in a function, as neither is implemented.

A name in the path of a module that is not found used to stand for the module that the declaration declares, as `missing` did for `a` in `module a = missing;`. Now a name in a path stands for what `Modules` noted, or for nothing. The first byte of such a name still gets `m`, from the `(` or the `=` just before it, as every word of the declaration but its paths stands for `m` (see "The kind of name decides where its referent is found").

A name that answers now, and did not before, is the module of a `using module shape;` and of `using shape::{Point};`, and each name that a `using` gives one by one, as `Point` there, which uses the `Point` of `shape` ([modules.md](modules.md), "A `using` is only for its own file").

Such a name can stand for several things at once, as an entity, a module and a module type can have one name. Here `inner` of the `using` stands for the variable and the module:

```c
// lib.clm
int inner = 3;

module inner { int depth = 1; }
```

```c
// main.clm
module lib = #include "lib";
using lib::inner; // `inner` is the variable and the module

int twice() { return inner + inner::depth; } // the variable, then the module
```

So the table keeps a name once for each thing that it stands for, and `Named.at` and `Name.at` give a list, which is one name but at such a `using`. Highlight and the references of the `using` are those of both, and going to a definition gives both.

Each name of a module, a functor or a module type also says where it is bound: the module that has it among its names (`Named.name.bound_in`, and [modules.md](modules.md), "A name of a module is known by the module that binds it"). Only a rename asks this (see "A rename follows what is matched by name").

## Two referents are compared by their ids

`Named.same` says whether two referents are one symbol, module, functor, module type or member. Symbols, modules, functors and module types are compared by their ids, and two members by their body and index. An id is a file and a number or an offset there, so two checks of one text give the same ids, and `Named.same` can compare referents of two checks.

## The place of a module is where `Modules` declared it

A `Modules.t` knows what a module declares, but not where. So `Modules` notes the name of each module and module type that it declares, with the module or what the module type declares, as it does for a symbol (`Modules.noted_name`, and [modules.md](modules.md), "Each name that declares a symbol is noted beside the module"). The table of the file then has them by what they stand for (`Named.places`), and `Check_index.declared` asks the table of each file, as for a symbol:

```c
module type Ord { // `Ord` declares the module type
    type Key;
}

module ints { // `ints` declares the module
    type Key = int;
}

module s : Ord = ints;   // `s` declares the instance of `Ord`
module t = s;            // `t` is an alias: it uses the instance `s`
module type Again = Ord; // `Again` is an alias: it uses what `Ord` declares

s::Key* first(s::Key* keys) { return keys; } // `s` uses the instance
```

| the name | noted as | a place of |
|---|---|---|
| `Ord` | declares, in a module | the module type that `Ord` and `Again` name |
| `ints` | declares, in a module | the module `ints` |
| `s` | declares, in a module | the instance `s` |
| `t` | uses the instance `s` | nothing |
| `Again` | uses the module type of `Ord` | nothing |

An alias only names again what is declared elsewhere (`Modules.naming`), so it is noted as a use, and `t` goes to `s`, and `Again` to `Ord`. Had it been a place, the alias in `module m = a::m;` in one file would be the first place of the `m` that `a.clmi` declares, if that file came first. The declaration is the first place, in the order of the files and of the text. A name that is declared in the braces of a module type is written `In_module_type` there, by the owner that `Modules` noted with it, as for a symbol.

An alias in a `.clm` that defines what its `.clmi` declares is no use, but a declaration of that (`Modules.Defines_declared`):

```c
// coll.clmi
module type Any { type Key; }

module cell(elem : Any) : Any<Key = elem::Key>;
module again(elem : Any) : Any<Key = elem::Key>;
```

```c
// coll.clm
module cell(e : Any) { type Key = e::Key; }

module again = cell; // `again` declares the `again` of `coll.clmi`, in a module
```

It is the one name of `coll.clm` for the functor `again`, as `cell` with braces is for `cell`, so the references of `again` find it there. Before, it was noted with the functor `cell`, which it names, and nothing in `coll.clm` declared `again`. The same holds for `module t = one;` of a `.clm` whose `.clmi` has `module t : Shape;`. The definition is still where the search goes, as the next sections say: `cell` for `again`, and the start of `one.clm` for `t`.

A body with a module type defines what that declares in the same way:

```c
// one.clm
type T = int;
```

```c
// main.clm
module one = #include "one";

module type Shape { type T; }

module type R { module t : Shape; }

module f(e : Shape) : R {
    module t = one; // `t` declares the `t` of the instance of `R` that the body starts from
}
```

That instance has the body as its code (`Instances.t.code`), as the instance that users of `f` see has. So `t` is defined at the start of `one.clm` too, and not in `R`.

An alias in a module type, as `again` in `module type Holds { module order : Any; module again = order; }`, is a module of its own, as each parameter with the module type has its own `again`. It is still another name for `order` (`Modules.aliased`), so it goes to `order`. Its definition is that of `order` too, also where `order` is defined in another file: in `module type Holds { module inner = t; }` of a `lib.clmi` that declares `module t : Shape;`, `inner` is defined where `t` is: at the start of `one.clm`, after `module t = one;` in `lib.clm`.

The code of a module can be a module that no name declares: the body in braces of `module one : Counter { ... }`, or the `cell(ints)` of `module made : Counter = cell(ints);`. Users see `one` and `made`, the instances of `Counter` that the names declare. So the search for a definition goes towards the code for as long as it finds places, and the last place is the answer, as for a symbol.

A file is a module that is declared by no name, as `module shape = #include "shape";` is an alias. Its place is its start. So only a module of an instance is looked for in the tables: one that is written in braces, that is given a module type, that a functor makes, or a parameter.

`Instances` knows the modules of instances that have no name of their own: a module in an instance, as `s::inner` if `Ord` had a module `inner`, goes to the `inner` of `Ord` (`Instances.base_of_nameless`). Its names have symbols of their own too, which no declaration has. So `s::Key` goes to the `Key` of `Ord`.

A module type of an instance, such as `one::Step` after `module one : Counter { ... }`, is declared by no name either. It is found in the module type that the instance is made from (`Instances.module_type_in_base`). It is found by what the module type is, and not by the name that the search came with, so `o::In` and `w::Alias`, after `module type Alias = In;` in the module type of `w`, find the same `In`.

What a functor makes is one too. After `module a = cell(int_ord);`, `a::holds` goes to the `holds` in the body of `cell`. That can be in another file, so the instances of all files that were read are looked at. If `cell` has a module type, the declaration of `a::holds` is the `holds` in there, as for any module with one.

## Going to a declaration or a definition

### A member goes to its name in the body

A body is known by its module, its file and the offset of its first token, as `struct` (`Symbol.Body_id`). `Definition` finds the file of the module that the body is in, and asks its table where the member is declared (`Named.places`). Its declaration and its definition are the same place.

```c
// shape.clmi
type Point = struct { int x; int y; };
```

```c
// main.clm
module shape = #include "shape";

int first(shape::Point p) {
    return p.x; // the member 0 of the body at 13 of `shape.clmi`
}
```

To check `main.clm`, the driver reads `shape.clmi`, and `Interface` notes there that the member 0 of the body at 13 is declared at 26..27. So the table of `shape.clmi` has it, and the definition of the `x` of `p.x` is a lookup there. A member of another module is found through its interface, as the check of `main.clm` reads nothing else of it.

A body that a functor makes for an application is the one written in the functor. So `count` of `a::Box` and of `b::Box` below go to one line, and `References.in_file` finds them together, as it does `a::checks` and `b::checks`:

```c
module type Any { type Key; }

module boxes(elem : Any) {
    type Box = struct { elem::Key* key; int count; }; // where both `count` go
}

module ints { type Key = int; }

module a = boxes(ints);
module b = boxes(ints);

int total(a::Box* first, b::Box* second) {
    return first.count + second.count;
}
```

A body of an instance of a module type, as `Pair` of `module p : Pairs = q;` where `Pairs` has the body, belongs to the module that made the instance, and not to the one that wrote it. Nothing here finds the module type that it was written in, so such a member goes nowhere, and two of them are compared by their body and index.

### A declaration is in the interface, a definition in the code

A declaration is looked for in the interfaces first, and a definition in the `.clm` files first.

To check `main.clm`, only the interfaces of other modules are read. So the `.clm` of one is read and checked when a definition in it is asked for (`Workspace.implementation`). The symbols of a module get the same numbers each time it is read, so `sum` is found there by its id.

The `.clm` does not have everything. `Point` above has its body in `shape.clmi`, so that is where it is defined.

### A module type declares, and the code behind it defines

An interface is the module type of a file, so a module type in a file follows the same rule:

```c
module type Counter {
    int next();
}

module one : Counter {
    int count = 0;

    int next() {
        count += 1;
        return count;
    }
}

int main() { return one::next() - 1; }
```

The declaration of `one::next` is line 2, and its definition is line 8. For `module two : Counter = one;` the definition of `two::next` is line 8 too, and that of `two` is `one`.

`next` of `Counter`, of `one` for its users and in the braces are three symbols. `Instances.made_from` goes one step from a symbol towards the code, and `Definition` repeats that until there is no step left. What a functor with a module type makes goes to the body of the functor in this way. In that body, a parameter has no code, so `elem::compare` is defined in the module type.

A functor in a module type follows the rule too. After `module c : Collections = coll;` the declaration of `c::sorted` is the `sorted` of `Collections`, and its definition is that of `coll` (`Instances.functor_in_code`).

The last step that has a place is the answer. A type that only the module type has is defined there.

### A search that comes through an application knows what a parameter is

```c
module type Any { type Key; }

module type CellOf { int size(); }

module type Maker { module make(elem : Any) : CellOf; }

module keys { type Key = int; }

module tools : Maker {
    module make(e : Any) {
        int size() { return 1; }
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
}

module a = apply(tools, keys);

int main() { return a::made::size() - 1; }
```

From `m::make` in `apply`, nobody knows what `m` is, and the answer is the `make` of `Maker`. For `a::made::size` it is `tools`, so the definition is the `size` in the braces of `tools`:

| step | leads to | what is known there |
|---|---|---|
| `a` is made by `apply` | `made::size` in the body of `apply` | `m` is `tools`, `elem` is `keys` |
| `made` is made by `m::make` | the `size` that `m::make` makes | the same |
| `m` is `tools` | the `size` in the body of `tools::make` | `e` is `elem`, which is `keys` |

So a step into a functor has bindings (`Instances.step`), and `Definition` keeps them with the search. Each binding also has the search as it was where the argument is written (`given.at`): the argument can be a parameter too, or a module of another file, and only there is it known what that is.

A step from a parameter to its argument also goes back to the names that the search had followed there. The body of one functor can be entered twice with other arguments, and that is no circle.

If the body of `apply` has `module copy = elem;`, then `a::copy` is a module of its own, but it has the names of `keys`. So the module leads to the `copy` in the body, and `a::copy::Key` is just the `Key` of `keys` (`Second_name_of_argument`). A step from that `Key` into the body would be wrong for every other use of `keys::Key`, which is the same symbol.

### What a module of an interface has is defined where the `.clm` says

A `.clmi` can give a module only its module type:

```c
// lib.clmi
module counter : { int add(int n); };
```

```c
// lib.clm
module counter {
    int count = 0;

    int add(int n) {
        count += n;
        return count;
    }
}
```

For a user of `lib`, `lib::counter::add` is a name of the `.clmi`, and the function has another symbol. So `defined_beside_interface` checks `lib.clm` and asks it what it defines `counter` as. The search goes on from there, also if that is a module of another file. It does the same for what a functor of a `.clmi` makes, and for a functor in the module type of `counter`. A functor that the `.clmi` declares and the `.clm` defines as another, as `again` above with `module again = cell;`, goes to that one (`Modules.defined_by_others`), so `coll::again` is defined where `cell` is. It remembers where it has been, as two files with a mistake can define a module as each other.

### Each step of a search is a lookup

A step asks what an instance, a `.clm` or a file has for one symbol, module or functor. Going through all the instances or all the declarations for each step would cost as much as the program for each search, and `References` makes one search for each name it compares. So a `Workspace` keeps a `Check_index` for each check that a search goes through. It asks the table of each file where a symbol, a module or a module type is declared (`Named.places`), and finds once what each instance leads to, in maps (`Instances.index`). The workspace also checks each `.clm` only once, as it knows a file by its canonical path, also when it is reached by two paths.

Each map keeps the first entry of each key, in the order in which the search went through the list before. So what a search finds does not change.

What is given for a parameter is the exception. It is paired with the parameter at each step that needs it, which costs as much as the module type of the parameter.

### A C name goes to its header

The check gives the places of what the C headers declare (`header_places`). A module of C headers goes to each header that it names (`Modules.header_files`).

Such a place is an offset, so `Definition` gives the text of the header with it (`Workspace.header_text`), for a client to find the line. It gives only the start of the name and not its end, as a macro can declare a name that is not written there.

## Finding the names that are the same thing

### Two names are the same where they are defined

`References.in_file` finds each name in the file that is spelled like the one at the offset, and that has the same definition. An editor marks these when the cursor is on a name (a highlight). In this file, from `checks` in `a::checks`, these are the `checks` of the body of `cell`, of `a::checks` and of `b::checks`. From `compare` in `s::compare`, they are that one, the one of `int_ord::compare`, and the one that `int_ord` defines:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b); // where `elem::compare` and `item::compare` are defined
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int checks = 0; // where `a::checks` and `b::checks` are defined

    int same(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b);
    }
}

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
}

module a = cell(int_ord);
module b = cell(int_ord);
module s : Ord<Key = int> = int_ord; // `s::compare` is defined by `int_ord`

int total(int x) { return a::checks + b::checks + s::compare(x, x) + int_ord::compare(x, x); }
```

`a::checks` and `b::checks` are two variables when the program runs, but they come from one line of code. Renaming that line renames both, so they are one name here. rust-analyzer does the same for the instances of a generic function.

`Identity` turns what a name stands for into its definition, as `Definition` finds it.

### What only a module type defines is compared by what it is

`elem::compare` and `item::compare` both have their definition in `Ord`. But each stands for what its functor is given, and the two functors are not related. So a definition in the braces of a module type does not count. The table of the file says that its name there is written `In_module_type`. There, two names are the same only if they stand for one symbol, module, functor or module type (`Named.same`). The same holds for a name that the search finds no place for.

### Another name in a module type is what it names, also in a parameter

A parameter has a module of its own for each module that its module type declares, also for one that is another name there. So `e::again` and `e::order` are two modules to the checker, and `e::again::rank` and `e::order::rank` two symbols:

```c
module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
    module again = order; // another name for `order`
}

module cell(e : Holds) {
    int difference(e::order::Key key) {
        return e::again::rank(key) - e::order::rank(key); // one `rank`, and one local for `e::again` and `e::order`
    }
}
```

Both are defined only in a module type, so they are compared by what they are, and would be two. But `again` is `order` in `Holds`, so the names of both stand for the `order` of `e`. `Identity.through_aliases` turns a referent of `e::again`, or of what is in it, into that of `e::order` before it is compared. `Instances` finds this where it pairs the module type with the parameter: the pair of `again` and `e::again` goes to the module that is paired with `order`, which `again` is another name for (`Instances.module_in_alias_target`).

The checker could put this on the module of the parameter itself, as the alias `again` has it in `Holds`. But then `Modules.same_module` would say that `e::again` and `e::order` are one, and that changes what the checker accepts. So only the editor follows it.

`module kept : Any = e::again;` in `cell` would still be a module of its own, as `Any` makes an instance for it.

### Only names spelled alike are looked at

Finding the definition of every name in the file would be wasted on names that cannot be the same. So only those spelled like the one at the offset are looked at (`Name.spelled`). The definition of what each stands for is searched for once for each referent, and kept in a `Named.Referent_map`, so 20,000 calls of `shape::sum` cost one search and 20,000 lookups in the map. Each search is a few lookups (see "Each step of a search is a lookup").

| file | names spelled alike | time |
|---|---|---|
| 22,500 lines, a local `i` in each of 2,500 functions | 12,500 | 0.02 s |
| 90,000 lines, the same with 10,000 functions | 50,000 | 0.09 s |
| 50,000 lines, two calls of a function `step` in each of 10,000 functions | 20,001 | 0.04 s |
| 40,000 lines, two calls of `shape::sum` of another module in each of 10,000 functions | 20,000 | 0.05 s |
| 2,000 modules that one functor makes, and `checks` of each | 2,001 | 0.01 s |
| 60,000 lines, a member `x` of a struct in each of 10,000 functions, with `p.x`, `q.x`, `s.x` and `.x = 1` there | 50,000 | 0.06 s |

Each time is of the query alone, after the check of the file, and the table of its names.

So the `again` of `module again = a;` is not marked from `a`, though it is another name for the same module. A word that is no name, as `#include` in `module shape = #include "shape";`, marks nothing.

A name whose definition is in a `.clm` that the check did not read has that file read and checked, once for each workspace, as for going to a definition.

### The references are the same names in every file that could have one

`References.in_workspace` does what `in_file` does, in each file that could have such a name. From `sum` in `main.clm` above, with a `shape.clm` that defines `sum`, the references are `shape::sum` there, the `int sum(Point* p);` of `shape.clmi`, and the `sum` that `shape.clm` defines. Each name is compared as in one file: it has the same definition, or is the same referent where that is in a module type.

The files are the open ones, with the text that the client has, and each `.clm` and `.clmi` in the folders of the workspace, with the text on disk (`Workspace.module_files`).

### Only the files that have the word are checked

A file can only use `sum` if its text has `sum` in it, so the others are not checked. This is how rust-analyzer finds them too. Each file that has the word is checked once, and its names spelled `sum` are compared, so the cost is that of checking those files.

### `_build` and hidden directories are left out

`dune` copies each source into `_build`, so every name would be found twice. A directory whose name starts with `.` or `_` is left out, with all that is in it.

### Without the declaration, the places that declare and define are left out

A client can ask for the references without the declaration (`~include_declaration:false`). Then a name that declares what it stands for is left out: both `sum` of `shape.clmi` and `shape.clm` above. `Identity.role` says which a name is, from the table of the file (see "A role is what the table says a name does").

## A rename follows what is matched by name

`Rename.at` finds the names that a rename changes. That is more than the references: a name that two modules have because one is matched against the other is renamed in both, or the program would no longer compile. ROTOR does this for OCaml, and calls the set the "value extension" (Rowe et al., PLDI 2019). These are three files:

```c
// ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b); // the name that is renamed
}
```

```c
// sorted.clm
module ord = #include "ord";

module sorted(elem : ord::Ord) {
    int first(elem::Key* keys) { return elem::compare(keys[0], keys[1]); } // renamed
}
```

```c
// main.clm
module ord = #include "ord";
module sorted = #include "sorted";

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; } // renamed: `ints` is given for `elem`
}

module words {
    type Key = long;

    int compare(long a, long b) { return (int)(a - b); } // not renamed: matched against nothing
}

module a = sorted::sorted(ints);

int total(int* keys) {
    return a::first(keys) + ints::compare(1, 2) + words::compare(1, 2); // `ints::compare` is renamed
}
```

From any of the four names that are renamed, the answer is the same four. The references of `compare` of `Ord` are only itself: `elem::compare` and `ints::compare` have other definitions. So a rename is a relation of its own, and `References` is left as it is. The test "a module type, a parameter and an argument, in three files" in `lib/semantic/test/rename_test.ml` has this program.

### What is renamed is a set that grows by links

A rename starts with what the name at the offset stands for, and adds each thing that is linked to one that it has, until there is none left. A thing here is a node: a symbol, a member, or a name of a module, a functor or a module type where it is bound (see below). Two nodes are linked when two modules are matched by the names in them, and both have the name (`Instances.matched_by_name`):

| two modules | from | the `compare` of the first is linked with that of the second |
|---|---|---|
| a module type and an instance of it | `module s : Ord = ints;`, `elem : Ord`, `Ord<Key = int>` | `Ord` and `s`, or `elem` |
| an instance and its code | `module s : Ord = ints;`, a body with a module type | `s` and `ints` |
| a parameter and its argument | `sorted(ints)` | `elem` and `ints` |
| a module of a `.clmi` and what the `.clm` defines it as | `module s : Shape;` and `module s = shape;` | `lib::s` and `shape` |
| a functor of a `.clmi` and the one that the `.clm` defines it as | `module max = impl::max;` | what the two make |
| a name in an instance and the one it is another name for | `module again = order;` in `Holds`, with `e : Holds` | `e::again` and `e::order` |

And the same for the modules and functors in each two, and for the module types in them. The names of the two themselves are not linked: `s` is not `Ord`. Neither are two parameters that are paired by their place, as `elem` of `sorted` in a module type with `e` of the one that has it. What an application makes is an instance too, so a rename goes on through it: after `module b = cell(ints); module sized : Sized = b;`, the `size` of `CellOf` is renamed with that of `Sized`, and of every other module with `Sized`.

A module can be matched against two module types that are not related. The rename then changes both, and all that is matched against either (user's decision; "a module matched against two module types" in the test). Renaming only one would leave a module that no longer has what the other asks for.

### A name of a module is one where it is bound

Two aliases of one module stand for the same module. Were they compared by that, renaming `t` in `module t = s;` would rename another `t` of `s` in another file, though the program compiles without that. So a name of a module, a functor or a module type is a node by the module that has it among its names, and its spelling ([modules.md](modules.md), "A name of a module is known by the module that binds it"):

| the name | the node |
|---|---|
| `t` in `module t = s;` of `one.clm`, and in `t::Key` there | `t` in `one` |
| `t` in `module t = one::s;` of `two.clm` | `t` in `two` |
| `s` in both | `s` in `one` |
| `again` in `module again = cell;` | `again` in `one`, and not `cell` |

A `.clmi` and its `.clm` are one module, so `s` of `module s : Shape;` in `lib.clmi` and of `module s = shape;` in `lib.clm` are one node. The uses of `s` in `lib.clm` stand for `shape`, but are bound in `lib` as `s`, so they are renamed with it, and `shape` is not.

The nodes are kept in maps whose keys are the same in each check of the files: a symbol and a member by their ids, and the module of a binding by its file or its instance (`Modules.Module_map`). So a node that one check finds is found again in the names of another file.

### The files are those that can name what is renamed

A file can only name what its module declares, or what a module that it includes declares, directly or through others. So when a node is added, the files of its module are checked, and each file that includes that module, and so on (`Workspace.including`). A file that matches `ints` against `Ord` includes the module of `Ord`, so it is checked before the set is known to need it, also if it has no `compare` in its text. A name that the body of a function declares is named only in its file, so a rename of it checks only that.

A parameter is named only in its file too, but the other files are checked for it. Where a module is matched against a module type, its functions must name their parameters as the module type does, and that can be in a file that only includes the module. These are three files:

```c
// ords.clm
module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; } // `a` to `left`: refused
}
```

```c
// lib.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted(elem : Ord) {
    int first(elem::Key x, elem::Key y) { return elem::compare(x, y); }
}
```

```c
// main.clm
module lib = #include "lib";
module ords = #include "ords";
module s = lib::sorted(ords::ints); // would be an error: `compare` does not name its parameters as in the module type
```

So an error that `main.clm` has already refuses the rename of a parameter in `ords.clm`, as it does for any other name that is not in a body.

Each file is checked once, and gives its links once. A link between a node in the set and one outside adds the second at once, with those that it is linked to. So the cost is that of checking the files, and of going through each link once. The files that include a module are found by parsing each module file of the workspace once, the first time that a rename asks.

### A rename is refused where it could be wrong

| refused | because | by `prepare` too |
|---|---|---|
| a file that it checks has errors | a module that a mistake leaves unknown can hide a link (user's decision) | only the file of the name |
| no name at the offset | | yes |
| a name of a C header, or of the compiler, as `size_t` | those files are not the user's | yes |
| a declaration in a module outside the workspace | the rename would change a file that the editor does not have | no: to know it reads every module file of the workspace |
| a member of a struct in a module type | it is not decided yet what renames it | yes |
| a name of a module whose binding is not known | the rename could change it or not | at the name itself |
| a `using` that brings in a thing that is renamed, and one that is not, by one name | renaming the `using` breaks the second, and leaving it breaks the first | at the name itself, if it stands for two things |
| a new name that is no identifier, or a keyword | `Rename.at` asks the lexer | no: it has no new name |
| a new name that clashes with another (see below) | a name would stand for something else, or a file would have an error | no: it has no new name |

Each is a `Rename.refusal`, with its message in `Rename.refusal_message`.

### A rename is checked with the new name

The new name can be there already. Renaming the global `total` to `count` here gives a program that compiles and returns something else:

```c
int total = 1; // renamed to `count`

int add(int count) {
    return total + count; // would be `count + count`, both the parameter
}
```

So `Rename.at` puts the new name in the texts, checks each of its files again with them (`Workspace.check_edited`), and compares what each name stands for before and after (`Clash.find`). Nothing is written to disk. The rename above is refused:

```
cannot rename `total` to `count`: `total` at `main.clm:4:12` would stand for what `main.clm:3:13` declares
```

The ids of the two checks can't be compared: a struct is known by the offset of its body, and that moves when a name before it gets longer. But a rename changes no token into two, so each name before is the one at the same place after (`Replaced`). The things that the names stand for are then paired, one to one. These are the names of the example:

| the name | before | after | |
|---|---|---|---|
| `total`, line 1 | the global | the global | declares it: the two are paired |
| `count`, line 3 | the parameter | the parameter | declares it: the two are paired |
| `total`, line 4 | the global | the parameter | a clash: the global is paired with the global |
| `count`, line 4 | the parameter | the parameter | as paired |

The names that declare something are paired first, in all files, as a declaration stands for the same thing in both. Without that, a use in a file that comes first would be taken for right, and the clash would be reported at the declaration.

This finds a clash in both directions, as what is renamed is on one side of each:

| renamed to `count` | the clash |
|---|---|
| `total` in `return total + count;`, where `count` is a parameter | the renamed name finds the parameter |
| the parameter `n` in `return n + count;`, where `count` is a global | the `count` that is not renamed finds the parameter |
| `total` of `one.clm`, where `main.clm` has `using module one;` in a module, and a global `count` | the `count` in that module finds the one of `one.clm`. `main.clm` need not have a `total` |

An error that a file has after the rename refuses it too, with the words of the compiler, as two declarations in one scope:

```c
int count = 1;
int total = 2; // renamed to `count`
```

```
cannot rename `total` to `count`: it would be an error at `main.clm:2:5`: the name `count` is declared multiple times (`main.clm:1:5`: previous declaration of `count` here)
```

One clash is reported, and the one that explains the others: in the first example with an `int* count`, `count + count` is also an error of types, but the message is the one about the parameter.

A new name that hides another is fine where no name changes its meaning, as a local `count` in a function that does not use the global. An alias that hides another alias of the same module is fine too.

The alternative is to ask the scopes at each name whether the new name is there. That is a second copy of the rules for blocks, members, `using`s, functors and interfaces, which would have to follow each change of the first. The check costs about as much as the first check of the files. The interfaces that it makes stay in the store, so the check of the open files after the edit takes them from there.

A rename that does not follow all that has to change together is refused here as well. A parameter is such a name, as it must have one name in the `.clmi` and the `.clm`, and a rename changes only one file:

```c
// lib.clmi
int twice(int n);
```

```c
// lib.clm
int twice(int n) { return n * 2; } // `n` to `count`: `twice` redeclared with a different name for a parameter
```

What no check of a file shows is not found: that a program has no `main` any more, or has one of the wrong type, which only a build asks, and that an `extern` function or variable stands for another C symbol.

### `prepare` refuses what the name and its file show

An editor asks whether a name can be renamed before it asks for the new name, and shows a refusal at once. `Rename.prepare` answers that from the name at the offset and the check of its file alone, which the editor's request already has, so it costs about as much as a hover. It reads no other file, not even the list of the module files of the workspace. It finds the same start as `Rename.at` (`seed_at`), so the two agree on all that it checks. What needs the other files, or the new name, only `Rename.at` refuses. These are two files, and `main.clm` has an error:

```c
// lib.clm
int limit = 3; // prepare: 4..9; at: cannot rename while `main.clm` has errors
```

```c
// main.clm
module lib = #include "lib";

int twice() { return lib::limit * missing; } // prepare at `limit`: cannot rename while `main.clm` has errors
```

To refuse the first at once, `prepare` would have to check each file that includes `lib`, which is the cost of the rename itself. The test "what prepare refuses, from the name and its file" has this program.

## A completion asks the compiler with a name that nothing has

`Completion.at` lists the names that can be written at the cursor: after the `::` of a path, and after a `.` or a `->` ("A member is offered from the type that the checker looked in"). These are the files, with the cursor after the `shape::` of a line that is not finished:

```c
// shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
```

```c
// shape.clm
int hidden() {
    return 1;
}

int sum(Point* p) {
    return p.x + p.y + hidden();
}
```

```c
// main.clm
module shape = #include "shape";

int twice(shape::Point* p) {
    int total = 0;
    shape::                       // the cursor: offers `Point` and `sum`
    total = 2 * shape::sum(p);
    return total;
}
```

A path with no name after its last `::` is not one that the parser reads, or the name is taken from the next line, as `shape::total` here. So the text is checked once more in memory, with a name at the cursor that the file has nowhere else (`Workspace.check_edited`):

```
the text that is checked        shape::completion_0
                                total = 2 * shape::sum(p);
        |
        |  the lookup of `shape::completion_0` finds `shape` and no last name,
        |  and the phase notes `shape` ("A path is noted by the phase that
        |  looks it up")
        v
Named.at, at `shape`            the module of shape.clmi
        |
        |  Modules.known_entities, module_names and known_module_types: each name
        |  that the lookup of the last name finds there
        v
Point, a type                   sum, a function
```

`hidden` is not there, as what other files see of `shape` is its `.clmi`.

No phase knows of a cursor, and no rule for names is written twice. What a module shows, through an alias, a `using`, a parameter or an applied functor, and that a name of two opened modules is ambiguous, is what the lookup of the compiler says. The alternative is to walk the scopes from the cursor in the tree of the unfinished text, which is a second copy of those rules.

It costs one check of the file, as `clam-lsp` has the check of the text without the name already. Nothing is checked if the token before the word is no `::`, `.` or `->`.

### The word at the cursor is replaced, and filters nothing

With the cursor in `su` or at its end, as in `shape::su`, the new name takes the place of the whole word, and so does the name that the user picks (`replaces`). A keyword is a word too, as `if` can be the start of `iffy`.

A word that starts at the cursor stays. With `|` for the cursor, the `p` of `int f(shape:: |p)` is the name of the parameter, and not one that is being written. So the text that is checked has `shape:: completion_0 p`, with a space after the new name, as the two would be one word in `shape::|p`.

All names of the module are in the answer, and not only those with `su` in them: an editor asks once, and filters as the user goes on writing.

A name that is spelled as a keyword has to be in backticks, so `text` is what to write and `name` is what to show: `` `type` `` and `type`.

### What is offered depends on what is before the path, and not after it

An unfinished line can be read as another thing than it will be. `shape::completion_0` and then `total = 2;` is the declaration of a `total`, though the user may want to write a call. So a path in an expression or a type is offered both the values and the types.

The other places are known from the words before the path, and there only what can stand is offered (`ending` in `completion.ml`, from the tree of the text that is checked). With this module,

```c
// coll.clm
module type Any { type Key; }

module ints { type Key = int; }

module cell(elem : Any) { int calls = 0; }

int size = 0;
```

these are offered in a file that has `module coll = #include "coll";`:

| after the `::` of | offered |
|---|---|
| `int n = coll::` | `size`, `ints` |
| `module a = coll::` | `cell`, `ints` |
| `module a : coll::` | `Any`, `ints` |
| `using coll::` | `Any`, `cell`, `ints`, `size` |
| `using module coll::`, and `coll::cell(coll::` | `ints` |

A module is offered in each, as the path can go on from it. In the middle of a path, as at the `ints` of `coll::ints::Key`, only modules are.

### What is `static` in a C header is offered where its copy is

```c
// counter.h
static int counter = 5;
int plain(void);
```

```c
// lib.clm
module h = #include "counter.h";
```

```c
// main.clm
module lib = #include "lib";
module h = #include "counter.h";
module type Any { type Key; }

int first() {
    return h::;         // the cursor: offers `counter` and `plain`
}

int second() {
    return lib::h::;    // the cursor: offers `plain`
}

module cell(elem : Any) {
    int third() {
        return h::;     // the cursor: offers `plain`
    }
}
```

The lookup finds `counter` in all three. To use it is an error in the last two, as the code there is in another C file than that copy of `counter` ([c_headers.md](c_headers.md), "A `static` variable or function has a copy in each C file"). `usable_entities` asks the rule of the compiler, `Static_of_header.other_copy`, for each name.

`using lib::h::` offers `counter`, as only its use is an error.

### A member is offered from the type that the checker looked in

```c
type Node = struct { int value; Node*? next; };

int first(Node* p, Node*? q) {
    int a = p.;     // the cursor: offers `value` and `next`
    int b = q.;     // the cursor: the same, and the `.` becomes `!.`
    return a + b;
}
```

The text is checked with a name at the cursor here too. The checker finds no member `completion_0`, and notes the name with the type of what is before the `.` (`Driver.analysis.unknown_members`, and [check.md](check.md), "A name that no member has is noted with the type that it was looked for in"):

```
the text that is checked      p.completion_0             q.completion_0
what the checker notes        completion_0: Node*        completion_0: Node*?
        |
        |  an optional at the start needs a `!`; then through each pointer
        v
the struct                    Node                       Node, with a `!`
        |
        |  Ty.member_names, in the walk that the checker finds a member with
        v
what is offered               value, next                value, next
what `value` makes of it      p.value                    q!.value
```

So calls, elements, chains, narrowing and the types of a functor's parameter are what the checker finds them to be, and what is offered is what `.` would find, with the members of an anonymous struct in its place.

`q.value` is an error, as `q` can be null. So the answer also has an edit of the operator, which goes with each item:

| before the cursor | with `p` a `Node*` | with `p` a `Node*?` |
|---|---|---|
| `p.` | `p.value` | `p!.value` |
| `p->` | `p.value` | `p!.value` |

After `if (q == nullptr) return 0;`, `q` is a `Node*`, and there is no `!`. A deferred statement is checked where it is written and at each exit that runs it, so there can be a note for each. If `q` can be null at one of them, there is a `!`.

One `!` is enough for a `Node**?`, as `.` goes through the two pointers. It isn't for a `Node*?* pp`, which would have to become `(*pp)!.value`. Nothing is offered there, as is the case for a member after one that is an error itself: `q.next.`, until it is `q!.next.`.

`Node n; n.` offers the members too, though `n` has no value yet and its use is an error. An abstract type, and a C struct with a part that is not implemented, have no members that are known.

### Nothing is offered where the compiler looks nothing up

A name that no phase looks up is not noted, so there is no answer in a comment or a string, after a functor or a type, or in code that is rejected before its paths are looked up, as the arguments of a functor that is not found. "What is missing" has the code that is not implemented yet.

## Every name of a file

`Occurrences.in_file` lists each name of a file, in the order of the text, with what it stands for, what it does with that (its role), and a moniker: a key that is the same for every name of one thing. An indexer writes one occurrence of SCIP for each, with the moniker as its symbol and the role as its role, a relationship for each name that has a `defined_by`, and the summary of each thing that the file defines as its documentation (`Summary.of_referent`).

For the `main.clm` of "One name through `Name.at`", in a folder with `shape.clmi` and `shape.clm`, it gives this, with the paths written from that folder:

```
7..12 shape    uses     shape.clm:0
38..42 area     defines  main.clm:38
43..48 shape    uses     shape.clm:0
50..55 Point    uses     shape.clmi:5
57..58 p        defines  local 0
71..75 copy     defines  local 1
79..80 p        uses     local 0
93..98 shape    uses     shape.clm:0
100..103 sum      uses     shape.clm:4
104..105 p        uses     local 0
109..113 copy     uses     local 1
114..115 x        uses     shape.clmi:26
```

The first `shape` uses the module that `shape.clm` defines, as its declaration here only gives it a name. `lib/semantic/test/occurrences_test.ml` prints this. Its other tests are fixtures, which show which names have one moniker with a tag under each name, and not the offsets (see "A test writes its answers under the code").

### The names come from one walk over the tokens

`Name.all` looks at each token of the file once, as `Name.spelled` does for one word, and keeps those that are spelled as a name and stand for something. `Name.at` on a token for each offset would find the same names, but would look for the token from the root of the tree each time.

### What a referent is, is found once

The identity and the moniker of a referent are the same for each of its names. So `Occurrences` finds them for the first name that stands for it, with one search, and keeps them in a `Named.Referent_map`, the map that `Named.places` has the declarations in. Its key is the referent that `Identity.through_aliases` gives, so `e::again` and `e::order` of "Another name in a module type is what it names, also in a parameter" are one local. Each later name of it costs a lookup in the map. The role of a name needs no search either (see below), so a file with 20,000 calls of `shape::sum` costs one search for `sum`, and not one to three for each call.

The search costs a few lookups (see "Each step of a search is a lookup"). What else the first name of a referent costs is bounded by the declarations of that referent: whether it is a local of a function, and whether the root declares it in the braces of a module type, are both read from `Named.places`.

On the files of the table in "Only names spelled alike are looked at", after the check:

| file | names | time |
|---|---|---|
| 22,500 lines, a local `i` in each of 2,500 functions | 37,501 | 0.04 s |
| 90,000 lines, the same with 10,000 functions | 150,001 | 0.16 s |
| 50,000 lines, two calls of a function `step` in each of 10,000 functions | 70,003 | 0.08 s |
| 40,000 lines, two calls of `shape::sum` of another module in each of 10,000 functions | 90,001 | 0.08 s |
| 2,000 modules that one functor makes, and `checks` of each | 12,008 | 0.02 s |
| 60,000 lines, a member `x` of a struct in each of 10,000 functions | 150,003 | 0.14 s |

With a search for each name, the file of `shape::sum` took 0.45 s.

### A role is what the table says a name does

The phases note whether each name declares what it stands for (`Named.site`). A name that declares it defines it if it is at one of the places of its identity, and declares it otherwise. Any other name uses it.

| role | the name | example |
|---|---|---|
| `Defines` | declares, where `Definition` finds the definition | `sum` in `int sum(Point* p) { ... }` of `shape.clm`, a local where it is declared, `compare` in the braces of `Ord` |
| `Declares` | declares, and the definition is elsewhere | `sum` in `int sum(Point* p);` of `shape.clmi` |
| `Uses` | declares nothing | `sum` in `shape::sum(p)` |

These are the three roles of git-nit's reader of SCIP (`Definition`, `Declaration` and `Reference`), where a declaration is a forward definition.

The name in the declaration of a module follows the same rule. Where the declaration is an alias, it declares nothing, and its name uses the module. Where it makes a module of its own, the name declares or defines it:

```c
module type Any { type Key; }

module type Has { module inner : Any; }

module ints {
    type Key = int;
}

module same = ints; // `same` uses `ints`, which is defined at `ints`

module pair(m : Has) {
    module alias = m::inner; // `alias` declares a module of its own
}
```

`alias` is a module of the body, which has the names of `m::inner` and is another module (`SPEC.md`, "Functors"). Its definition is that of `m::inner`, the `inner` of `Has`, so its name only declares it.

### A moniker is where the thing is defined

What other files can name has the moniker `Global`: the places that `Identity` has for it, each the canonical path of the file and the offset of the name there. `/src/shape.clm` and 4 is `sum`.

- It is unique, as one name does not define two things. Two folders of the workspace can each have a `x.clm`, and their names have two monikers.
- It is the same for both instances of a functor, as `Identity` counts them as one thing: `a::checks` and `b::checks` are both the `checks` of `cell` in the test.
- It is the same in each run on the same text, and it changes when the text before the name does. An index is of one state of the files, so that is enough.
- It needs no form of its own for each kind of thing: a member, an enumerator and a module are all a place.

The path is not written from a folder of the workspace, as two folders can hold the same path, or one folder another. An indexer knows the root of its repository, and writes the paths from there, as git-nit does.

A path of modules, as `shape::sum`, would last through more edits, and read better. But a local, a member of a struct with no name, and what a functor makes would each need a form of their own, and an alias gives one thing two paths. git-nit's indexers name a symbol by its place too.

### What a module type declares is known by its place in the braces

The `Key` and `compare` of `module type Ord { ... }` are defined only there, so the moniker of each is that place, for its declaration and for each name of it in the braces.

What a module has from its module type, as `elem::compare` in a functor with `elem : Ord`, is defined in the same braces. But it is another thing for each module: `elem::compare` and `item::compare` are not one. So it is a local of the file, and its `defined_by` is the moniker of the place in the braces. An indexer writes that as a relationship of SCIP, so that a reader can go from `elem::compare` to the `compare` of `Ord`:

```c
module type Any { type Key; }

module type Has { module inner : Any; }

module pair(m : Has, n : Has) {
    type First = m::inner::Key; // `inner` local 0 and `Key` local 1, defined by those of the braces
    type Second = n::inner::Key; // local 2 and local 3: another module
    type Again = m::inner::Key; // local 0 and local 1 again
}
```

`Occurrences` tells the two apart by the declarations of the file: if the file declares the referent at the place in the braces (`Named.places`), the referent is what the module type declares. `elem::compare` is declared by no name. Only the declarations of the file itself are looked at, so a name that stands for what a module type of another file declares is a local with a `defined_by` too.

### What only one file can name is numbered in that file

A local of a function, what a module has from its module type, and what no search finds a place for, are `Local` monikers. They are numbered from 0 in the order in which the file first names each, as the moniker of each referent is found for its first name. Two files can each have a `local 0`, as two documents of SCIP can.

A local of a function is a variable, a parameter, or a type or an enumerator that a function declares. A member of a struct that a function declares is not one: it is known by its place, as every member is.

The numbers are kept with the monikers, by what the names stand for, as `Named.same` compares them (`Named.Referent_map`): a symbol by its id, a functor and a member by what they are, a module in a `Modules.Module_map`, and a module type in a `Modules.Module_type_map`. `Module_map` knows a module by its file, or by its instance, which a module with braces and each instance of a module type have of their own.

## An index of SCIP

`clam-scip` writes the names of the modules in a directory as an index of SCIP, which code browsers and review tools such as git-nit read:

```
clam-scip --output index.scip src
```

`Scip_index.index` makes a document for each module file of a workspace whose folder is the directory, from `Occurrences.in_file`. This is part of the document of `main.clm` in `lib/scip_index/test/scip_index_test.ml`, decoded again: the line, the bytes, the text there, the role and the symbol:

```
  16:19-22 Key      0 local 2
  18:21-28 compare  0 local 5
  22:7-8 a        1 clam . . . `main.clm`/347.
  28:9-13 word     1 local 7
  28:31-35 copy     1 local 8
  30:18-21 sum      0 clam . . . `shape.clm`/4.
```

and of its symbols:

```
  local 5, compare
    clam: int compare(Key, Key)
    defined by clam . . . `main.clm`/74.: true
```

### A symbol is the moniker, from the directory

A global moniker is `clam . . . ` and a descriptor `` `path`/offset. `` for each place, with the path from the directory and each backtick in it doubled, as git-nit's indexers write theirs. The path has a `.` at least, which a name in backticks must have, and the offset is a bare name. A local is `local n`, which SCIP keeps to its document. Each symbol has the name as it is spelled as its `display_name`, so that a viewer does not show the offset.

A name of a C header has the absolute path of the header, which is outside the directory. It has a symbol and no document, as the header is no file of the project.

A module file that is a symbolic link to a file outside the directory has no document either, as SCIP has the path of each document from the directory. `clam-scip` names it on standard error, and each file that could not be checked, which has a document with no names.

### Defines is a definition, and declares is a forward definition

`Defines` is the role `Definition` (1), `Declares` is `ForwardDefinition` (64), which is what SCIP has for a declaration, and git-nit reads as one, and `Uses` has no role. Each symbol that a document defines has its summary (`Summary.of_referent`) as its signature, in the language `clam`. A local that has a `defined_by`, as `elem::compare`, has that as a relationship `is_definition`, also where the document only uses it.

### A position is a line and a byte

The documents say `UTF8CodeUnitOffsetFromLineStart`: a character is a byte, as an offset of the compiler is. So the `copy` after `"日本"` above starts at byte 31 of its line, and nothing is converted. A name that a backslash and a newline splice, as `su\` and `m` on the next line, has a range of two lines. A reader that counts UTF-16, as git-nit does, converts with the text of the file, which SCIP allows. Each document finds its lines once (`Source.Lines`).

### A summary finds the type of a local in a map

A summary of a local looks up its type in the map that the check keeps of the locals of the file (`Driver.analysis.locals`). Finding the type again for each summary cost as much as the file had locals, for each local: the index of one function of 4,000 locals took 2.65 s. With the map it takes 0.07 s of the processor, and 0.22 s for 16,000.

### The encoding is made by ocaml-protoc

`lib/scip_proto` has the `scip.proto` of SCIP 0.10.0, as git-nit has it, and ocaml-protoc makes its types and its binary encoding. That is less code of our own than an encoder of the fields that are used, and the test decodes what it wrote with the same code.

## A test writes its answers under the code

The tests of the queries are fixtures of `Test_fixture` ([fixture.mli](../../lib/test_fixture/fixture.mli), [marks.mli](../../lib/test_fixture/marks.mli), [name_checks.mli](../../lib/test_fixture/name_checks.mli)), as rust-analyzer writes its tests: the files of a small project in one string, with marks under the lines. `Fixture_queries.check` in `lib/semantic/test` asks each query at each name with a tag, and compares what `Semantic` gives with the labels:

```ocaml
let%expect_test "a function that the interface declares" =
  check [ Hover; Declaration; Definition ]
    {|//- /shape.clmi
int sum(int a, int b);
//  ^^^ sum decl
//- /shape.clm
int sum(int a, int b) { return a + b; }
//  ^^^ sum def
//- /main.clm
module shape = #include "shape";
int twice(int a) { return shape::sum(a, a); }
//                               ^^^ sum
|};
  [%expect {| sum: int sum(int, int) |}]
```

A mark points at the characters above its `^`, in the closest line that is no mark. The marks are not in the text that is checked, so its lines and offsets are those without them.

| The label | What it says |
|---|---|
| `sum` | a name of the tag `sum`. The names of one tag are the same thing: the highlights and the references of each. Each one in a file that is open is asked about. A tag is any word, as `elem::Key`. |
| `sum decl`, `sum def` | the declaration, or the definition, of the names of its own tag |
| `decl:shape`, `def:shape` | the same for the names of another tag, at a place that is no name of it, as the start of the file that `shape` includes |
| `\|` in the place of `^` | a place between two bytes: the start of a file, or a question that is no name, as the keyword `return` |
| `error: MESSAGE` | a diagnostic. Every diagnostic of each file of Clam must be in the fixture. |

`//- /shape.clm` starts a file, open in the editor and not on disk. `saved` after it puts it on disk too, and `closed` only on disk. `//- /link -> /real` makes a symbolic link. The hover is not in the marks: each tag gets a line in the `[%expect]`. A tag whose hovers differ gets its lines there, with the hover of each place under it:

```
second, which differs:
    t::second::Key n = 0;
//     ^^^^^^ module t::second
    tt::second::Key p = 0;
//      ^^^^^^ module tt::second
```

To write a test, write the program with a tag under each name to ask about, and run it. When the answers are not those of the fixture, it fails and prints the fixture as the answers have it, which is the test to keep once it has been read. This is the test above without the marks in `shape.clmi` and `shape.clm`, after the hover of `sum`:

```
The fixture as written:
//- /shape.clmi
int sum(int a, int b);
//- /shape.clm
int sum(int a, int b) { return a + b; }
//- /main.clm
module shape = #include "shape";
int twice(int a) { return shape::sum(a, a); }
//                               ^^^ sum

and as the answers have it:
//- /shape.clmi
int sum(int a, int b);
//  ^^^ decl:sum
//- /shape.clm
int sum(int a, int b) { return a + b; }
//  ^^^ def:sum
//- /main.clm
module shape = #include "shape";
int twice(int a) { return shape::sum(a, a); }
//                               ^^^ sum
```

Questions of one tag that get different answers are split into `sum`, `sum.2`, and so on: a `Key.2` in a test is another `Key`. A test can name them better by hand, as a tag is any word: `elem::Key` says which `Key` it is. The answers were lines and columns in an expect block before, which a reader could only check by counting.

`basics_test.ml` has the test above. `name_test.ml` checks `Name.at` with the query `Name_checks.Name_at`: each question must find the name of its tag that is around it, as in "One name through `Name.at`". `queries_test.ml` keeps three tests that a fixture cannot write: the example above, which calls the API with an offset, a file that is not there, and one check for two paths to a file.

### The names of a file are checked the same way

`Fixture_queries.check_occurrences` checks every name of each file, as `Occurrences.in_file` gives them, with `Occurrence_checks`. Each name has a mark, and the names of one tag have one moniker. `def` and `decl` are the role, and no word is `Uses`. `local` is on the first name of a local. `def:TAG` at a place says that the moniker of `TAG` is that place, or, for a local, that it is defined by it:

```c
module type Ord {
//          ^^^ Ord def
    type Key;
//       ^^^ Key def def:elem::Key
}

module cell(elem : Ord) {
//     ^^^^ cell def
//          ^^^^ elem def
//                 ^^^ Ord
    elem::Key keep(elem::Key key) { return key; }
//  ^^^^ elem
//        ^^^ elem::Key local
//            ^^^^ keep def
//                 ^^^^ elem
//                       ^^^ elem::Key
//                           ^^^ key local def
//                                         ^^^ key
}
```

`elem::Key` is a local of the file, defined by the `Key` of `Ord`, and `elem` is global: its moniker is the place of the parameter, whose name defines it. The offsets of a moniker are in one test, "the example of occurrences.mli", which prints them as the table above.

### A rename is checked by its sets

`rename_test.ml` asks `Rename.at` at each name with a tag, with `Rename_checks` ([rename_checks.mli](../../lib/test_fixture/rename_checks.mli)). A tag is a set: a rename at any name of it changes exactly the names of that tag, in every file. `refused: MESSAGE` says that a rename there is refused. This is the test "what a rename refuses", shortened:

```
//- /main.clm
module c = #include "<stdlib.h>";

int positive(int n) {
    return c::abs(n);
//  ^^^^^^ refused: there is no name here to rename
//            ^^^ refused: cannot rename `abs`, which a C header declares
}
```

### A completion is checked by what is offered

`completion_test.ml` asks `Completion.at` at each `|` with an `offers`, with `Completion_checks` ([completion_checks.mli](../../lib/test_fixture/completion_checks.mli)). The label has all that is offered, each with its kind. `offers for WORD` says that the word is replaced, and `offers: nothing` that there is no answer:

```
//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//- /main.clm
module shape = #include "shape";
int f(shape::Point* p) { return shape::su; }
//             | offers for Point: Point type, sum function
//                                     ^^ error: cannot find `su` in module `shape`
//                                       | offers for su: Point type, sum function
int count = 1;
//      | offers: nothing
```

`offers for na with -> as !.: name member` says that the operator changes too. `print_completed` takes an item at each mark, prints the text with its edits, and checks that.

## What is missing

- A completion of anything but a name after `::` and a member: a plain name, a designator, the name of a file in `#include`, and a keyword.
- A completion after `struct c::`, as the tags of a C header are not listed, and in the braces of `using shape::{Point};`.
- A completion in code that is not implemented yet, as its paths and members are not looked up: `sizeof`, `typeof`, `static_assert`, type arguments, the arguments of a macro, and a `switch` between modules.
- A completion after `using shape::` offers a name that the file has already, which is an error to bring in.
- A completion of a member outside of functions, as in `int copy = origin.x;`: a `constexpr` struct is not implemented, and nothing else there has members that can be read.
- A completion of a member on a line that is not finished, if the next line is an assignment that starts with a `*` or a `(`, as `int k = p.` before `*r = 1;`. The two are read as one: `p.completion_0 * r = 1`, a product that is assigned to, or a call for a `(`. An assignment is an error inside an expression, and the parser puts all of it in an `ErrorTree` (`misplaced_assignment` in `lib/parser/expr.ml`), which the checker does not look into. After a `p.` that is a statement of its own there is an answer, as an assignment can be there.
- A completion of a member through an optional that is not the first thing: `pp.` for a `Node*?* pp`, and the second `.` of `q.next.` for a `Node*? q`.
- A completion after the second `::` of `return shape:: + shape::;`. The parser skips what follows the first path that is not finished.
- What a functor of a `.clmi` makes, where the `.clm` defines the functor by an alias, is defined in the `.clmi`: `b::Key` after `module b = coll::again(ints);` goes to the `Key` of `Any`, and not to that of the body of `cell`.
- Going to a member of a body in a module type, as `first` of `p::Pair` after `module p : Pairs = q;`.
- A summary of a type that is declared in a function.
- The place of a C name that is not implemented.
- Options such as `-I` and `-D`.
- The index has no `external_symbols` for what the C headers declare, so a viewer has no summary of `abs` in `c::abs(n)`.
- A rename of a member of a struct that a module type declares.

## Where to look

1. `lib/semantic/workspace.mli`: what a query reads, and what it remembers.
2. `lib/semantic/name.mli`: `at`, `word_at` and `spelled`, and the walk from an offset to a referent. In `name.ml`, `referent` tries each kind of name in turn.
3. `lib/named/named.mli`: what a name can stand for, and `same`, and the table of the names of a file that the phases noted.
4. `lib/semantic/definition.mli`: the search for a declaration or a definition. `check_index.mli` has what it looks up.
5. `lib/semantic/identity.mli` compares two referents by their definitions, and says the role of a name from its site. `references.mli` uses it to find the names that are the same thing.
6. `lib/semantic/occurrences.mli`: every name of a file, with its role and its moniker, found once for each referent. `moniker.mli` says what a moniker is.
7. `lib/semantic/summary.mli`: what a name or a referent stands for, as Clam. `name_kinds.mli`: what kind of thing each name of a file stands for.
8. `lib/semantic/instances.mli` finds what the modules of instances are made from.
9. `lib/semantic/rename.mli`: the names that a rename changes, and what `prepare` refuses before the new name is known, with `Instances.matched_by_name` for the links and `Workspace.including` for the files. `clash.mli` compares the names before and after it, whose places `replaced.mli` has.
10. `lib/semantic/completion.mli`: the names that can be written at a cursor. In `completion.ml`, `at` finds the word, `offered_at` checks the text with the new name, `unfinished_path` finds the module before it, and `usable_entities` leaves out what is an error to use there. `member_names_at` finds the type before a `.`, and `operator_edit` what the operator becomes.
11. `lib/scip_index/scip_index.mli`: the index of SCIP, and `bin/clam-scip/main.ml`, the command.
12. `lib/semantic/test`: `completion_test.ml` checks `Completion.at` with `Completion_checks`, `rename_test.ml` checks `Rename.at` with `Rename_checks`, `rename_clash_test.ml` what it does with a new name that is there already, `name_test.ml` asks `Name.at`, `queries_test.ml` the queries through a workspace, `occurrences_test.ml` checks the names of whole files, and `name_kinds_test.ml` prints the kind of each name under it. `basics_test.ml`, `functors_test.ml`, `modules_test.ml`, `interfaces_test.ml` and `c_headers_test.ml` ask hover, declaration, definition, highlight and references at the names of fixtures, as an editor does, and check the answers against the marks under them (`fixture_queries.ml`, and "A test writes its answers under the code"). A new case about what a name stands for, where it goes, or which names are the same thing goes here. `lib/lsp/test` tests only the protocol.
