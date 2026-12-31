# Semantic

`lib/semantic` answers questions about a file that has been checked: which name is at an offset, what it stands for, and where that is written. It speaks in the terms of the compiler: offsets and spans in bytes (`Source.Offset.t`, `Source.Span.t`), symbols, modules and members. It knows nothing of an editor, of lines and columns, or of the Language Server Protocol, and its `dune` file has none of `linol`, `eio` or `lsp`.

The language server ([lsp.md](lsp.md)) is one client of it. It turns the line and character that an editor sends into an offset, asks `Semantic`, and turns the spans that come back into ranges of the protocol.

```
editor          lib/lsp                       lib/semantic
--------------  ----------------------------  ------------------------------
line, char  ->  Text_pos.offset           ->  Name.at analysis offset
                                          <-  { span; referent }
range       <-  Text_pos.range span
```

## One name through `Name.at`

These are two files:

```c
// shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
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
         |   is it the name in a declaration?       no
         |   is it the name of a member?            no
         |   is it in a path?                       yes: `shape::sum`
         |       is it before the last name?        no, so not a module
         |       what does `Resolve` say of it?     the function `sum`
         v
  { span = 100..103; referent = Symbol sum#1 }
```

A `Name.t` is a name in the text, its `span`, and its `referent`, which is what it stands for (`Referent.t`): a symbol, a module, a functor, a module type or a member. These are other offsets in the same file, as the test in `lib/semantic/test/name_test.ml` prints them:

```
7: `shape` at 7..12 is module shape
18: `#include` at 15..23 is module shape
52: `Point` at 50..55 is symbol Point#0
75: `copy` at 71..75 is symbol copy#2
86: nothing
96: `shape` at 93..98 is module shape
100: `sum` at 100..103 is symbol sum#1
115: `x` at 114..115 is member x, the 0 of its body
```

The offset 75 is just after `copy`, and gives that name: an editor has the cursor behind a word that was just typed. The offset 86 is on `return`, which is no name.

`Name.spelled analysis "copy"` gives both `copy`, at 71..75 and 109..113, each with the symbol `copy#2`.

## The kind of name decides where its referent is found

`Name.at` answers from what the check found. Where it looks depends on the kind of name:

| The name is | Example | Found in |
|---|---|---|
| a name that a function declares | `copy` in `auto copy` | `Resolve.definition` |
| a name that is declared outside of a function | `area` | `Declarations` |
| a path in a function or an initializer | `shape::sum` | `Resolve.use_at` |
| a type in a declaration outside of a function | `shape::Point` | `Modules.lookup`, or `Modules.lookup_tag` for a tag of C |
| a module in a path | `shape` in `shape::sum` | `Modules.modules_along` |
| a module type | `Ord` in `module s : Ord = a;` | `Modules.lookup_module_type` |
| what is given a type in one | `Key` in `Ord<Key = int>` | `Modules.find` in what `Ord` declares |
| a member or a case that is used | `x` in `copy.x`, `.x = 1` and `case .number(n):` | the `members` that the check noted |
| a member or a case that is declared | `x` in `struct { int x; }` | `Members.declared_by` |

In `module shape = #include "shape";` every word stands for the module. In `module m = a::b;` and `module m = f(a::b);` each name in a path stands for what it names, and every other word for `m`, but not what is in its module type. A functor is a referent of its own (`Functors`), as it is no module. One that a `.clmi` declares is written there and in the `.clm`, with one id, so its declaration is in the first and its definition in the second. One that a module type declares has an id for each module or parameter with that module type, and `Instances.functor_declared_as` goes back to what is written.

## A name is looked up from the innermost body around it

The names of a path are looked up from the innermost body that the name is in: that of a functor, of a `module m { ... }`, or the file (`names_at` in `name.ml`). So `elem::Key` below stands for the `Key` of `outer::elem`, and not for that of `a.clm`:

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

    type Pair = struct { elem::Key a; };
}
```

The bodies that the name is in are found from its token up, through the declarations that hold it. Searching the declarations of the file for the one that holds it cost as much as the file was long, and a highlight asks this for many names.

## A member is what the check found from the type

Which `x` the `x` of `copy.x` is depends on the type of `copy`, which only the check knows. So the check notes, for each name of a member or a case that it looks up, the body that has it and its index there (`Typed.named_member`). `Name.at` finds them by the offset of the name.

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

A member of an anonymous struct is one of that struct, as `depth` above, so its name is found in the inner body. A name in a function that the check stopped in before it reached the name stands for nothing.

## Two referents are compared only within one check

`Referent.same` says whether two referents are one symbol, module, functor, module type or member. Two symbols are compared by their ids, and two members by their body and index. Two modules are compared as `Modules.same_module` does, which compares some of them by the value itself. Two checks of one file make two such values, so `Referent.same` is no equality across checks.

## A place comes from the syntax, as a `Modules.t` has none

A `Modules.t` knows what a module declares, but not where. These modules find the places, for the searches of the language server:

`Declarations` goes through the syntax of a file and finds where the name of each symbol is.

`Instances` knows where each module gets its name, if that is not a file. `outer::elem` above is one that is written in braces, so it goes to the name before them.

It also exists for a module that has a module type, as `s` in `module s : Ord = a;` or a parameter of a functor. Its names have symbols of their own, which no declaration has. So `s` goes to where `s` is written, and `s::Key` to the `Key` of `Ord`.

A module type is found by what it declares (`Module_types`), as another name for it has the same. One that is inside an instance, such as `one::Step`, is found in the module type that the instance is made from.

What a functor makes is one too. After `module a = cell(int_ord);`, `a::holds` goes to the `holds` in the body of `cell`. That can be in another file, so the instances of all files that were read are looked at. If `cell` has a module type, the declaration of `a::holds` is the `holds` in there, as for any module with one.

## Where to look

1. `lib/semantic/name.mli`: `at`, `word_at` and `spelled`, and the walk from an offset to a referent. In `name.ml`, `referent` tries each kind of name in turn.
2. `lib/semantic/referent.mli`: what a name can stand for, and `same`.
3. `lib/semantic/members.mli` goes between the name of a member and its body.
4. `lib/semantic/declarations.mli`, `instances.mli`, `module_types.mli`, `module_type_bodies.mli` and `functors.mli` find where things are written.
5. `lib/semantic/test/name_test.ml` drives `Name.at` with offsets.
