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
- They are read together with the modules (see below), once the functions, variables and types of the file are known, as a name given by a `using` clashes with any of them.
- They are kept in the `Modules.t` for its own file. `find` does not see them, so neither does a path from another module.
- `lookup` looks in what the module declares, then the names given one by one, then the modules opened whole, then the prelude.
- The macros of a C header that cannot be used are kept apart, in `unusable_macros`. They are looked at only when a name was not found, for an error that says why (`explained`).
- All headers are modules with one id, so two of them are compared as values and what they declare by symbol.
- When a module opened whole was not found, a name that is not in scope is not reported, as it could have been in that module.

## Modules and aliases

`read` goes through the declarations twice: first for functions, variables and types, whose order does not matter, and then for modules and `using`s, in order (`module_or_using`). The path of a `using` or of an alias (`module_of_path`) is looked up with what the second pass has reached, so it sees only what is above it and cannot lead back to itself.

- An alias binds its name to the `Modules.t` that the path leads to. Nothing after this phase knows that there was an alias: what is named through it has the symbols of the module itself.
- `module_names` has where the file first gives each name that a module can have, by a module declaration or by `using m::name`. A path that starts with one of these before it is declared is an error (`declared_below`), also where a module opened whole has the name, which would otherwise mean one module in the path and another in the rest of the file. The names of `using m::name` count even if they turn out not to be modules.
- `lookup`, for everything else, uses the finished `Modules.t`, so a function can use an alias that is declared below it.

## Module types

A module type is a `Modules.t` too: what a module of it declares. It is read as an interface is, with a scope around it (`around`) for the names of the file, and is in the same second pass as modules, so its path sees only what is above it.

- What it declares has symbols of the file, numbered after those above it. `written` has the module types of a file by their offset, as `Interface` goes through the syntax again to read the types in them.
- `S<N = T>` is an instance of `S` (`instantiate`): every name in it has a symbol of its own, and `N` is complete. `Interface` gives each symbol its type, from that of the symbol in `S` that has the same name.
- The body of a struct or an enum is a type of its own in each instance, so a `Body_id` has the `Instance_id` of the one that it is from. `has_body` tells whether a body is the module type's own.
- An alias, `module type A = B;`, is the same `Modules.t`.

## Errors

A name whose declaration was reported, such as a module whose file is not found, is bound to `Unknown`. Using it is not a second error.

## Not implemented

What is still to come (`architecture.md`, "Order of work") is reported by `Diagnostic.not_implemented`. Attributes and `alignas` are not looked at, here or in `Resolve`: `Interface` and `Check` report them.
