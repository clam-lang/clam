# Modules

`Modules` turns the declarations of a file into a `Modules.t`: the functions, variables, types and modules its top level names, each with its symbol. It is pure. The driver passes it a function from the name in an `#include` to the module, and that function says when there is no such file or when the include would close a cycle.

- `of_interface` reads a `.clmi`. `of_implementation` reads a `.clm`, starting from the module its interface gave, if it has one.
- Function bodies are not read. The driver uses `of_implementation` for an included module with no `.clmi`, and no error in its bodies is reported there.
- A `Modules.t` has no links to a syntax tree.

## Symbols

A `Symbol.t` is a module and an index in it. The module is identified by the path of its file with links followed and no extension. Indexes are given in the order names are declared, the interface first. A function the interface declares keeps that symbol when the `.clm` defines it, so the module and those that include it agree without the second reading the `.clm`. `Resolve` numbers a module's locals after its top level.

## Definitions owed

An entity is `Complete` or `Needs_definition`. A function declared without a body needs one, and so does everything a `.clmi` declares, except with `extern`. What is still owed at the end of the `.clm` is an error.

A name is `extern` in every declaration of it or in none, and in both the `.clmi` and the `.clm`. A module that sees only the `.clmi` would otherwise link against the wrong symbol. One with a body or an initializer is reported here too, and still counts as only a declaration.

Two definitions of a name are an error, and so are two declarations of one variable. C23 allows `int x; int x;` at file scope as tentative definitions. Two declarations of one type are an error too, as in OCaml. `type N;` declares an abstract type and is only for a `.clmi`.

## `using`

`used` is what the `using`s of a file bring in: the names given one by one, and the modules opened whole, which are searched only when a name is looked up.
- They are read after every declaration, each without the others, so their order does not matter.
- They are kept in the `Modules.t` for its own file. `find` does not see them, so neither does a path from another module.
- `lookup` looks in what the module declares, then the names given one by one, then the modules opened whole, then the prelude.
- The macros of a C header that cannot be used are kept apart, in `unusable_macros`. They are looked at only when a name was not found, for an error that says why (`explained`).
- All headers are modules with one id, so two of them are compared as values and what they declare by symbol.
- When a module opened whole was not found, a name that is not in scope is not reported, as it could have been in that module.

## Errors

A name whose declaration was reported, such as a module whose file is not found, is bound to `Unknown`. Using it is not a second error.

## Not implemented

What is still to come (`architecture.md`, "Order of work") is reported by `Diagnostic.not_implemented`. Attributes and `alignas` are not looked at, here or in `Resolve`: `Interface` and `Check` report them.
