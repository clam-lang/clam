# Architecture

The plan for the whole compiler. Every phase but `mono` exists, those from `modules` on for the first two steps only (see "Order of work"). The backend still writes one C file for each module and compiles them together.

```
source -> lex -> parse -> CST/AST
  -> modules    module-level names, aliases, signatures, functor headers, module switches
  -> resolve    names in bodies bound to symbols
  -> interface  what other modules may depend on
  -> check      types, coercions, narrowing, inference, members and method calls
  -> lower      to Core, a small typed IR, still generic
  -> mono       generics and functors instantiated
  -> backend    one object file per module
  -> link
```

- `modules` comes before `resolve` because resolving `counts::Map` needs the contents of `coll::sorted_map(word_ord)`, and a module switch needs `target::os` evaluated.
- Backends are pluggable and take monomorphised Core. The first emits C; LLVM is the eventual one. Core does not depend on C: it states what an operation does and does not inherit C's undefined behaviour.

## Core

Core is structured: blocks, `if`, `loop`, `switch` and `break` to a named block, with mutable locals whose address can be taken. C6 has no `goto`, so this expresses every function. The LLVM backend will emit locals as stack slots and leave SSA to `mem2reg`.

- `lower` removes sugar: `for` and `while` become `loop`, method calls become calls, and coercions and bounds checks are explicit.
- `defer` bodies are copied to each exit from their scope, innermost first, after a return value is computed. Which ones run at an exit is known from the source. If the copies get too big, exits can share one copy and switch on a saved destination.
- There is no control-flow graph. If something needs one (our own optimiser, a native backend, coroutines, lifetime analysis), it is built from Core after `mono`.

## Order of work

A thin slice goes through every phase to a running program first. Features are then added one at a time, each through every phase and with end-to-end cases.

1. The slice: functions, `int` and `bool`, locals, statements except `defer`, calls, `extern`, two files joined by `#include` with a `.c6i` for one of them, and the C backend.
2. Structs and pointers. Still missing: unions, pointer arithmetic, comparing the order of pointers, function pointers, method calls, anonymous members, bit-fields, and nested designators.
3. Every integer type, with `#as`, `#trunc` and `#narrow`.
4. Arrays and slices. Still missing: names in a length, which wait for `constexpr`, designators of elements, and `T[*]` with an initializer that is not in braces.
5. `const` and string literals. Still missing: `const auto`, and character constants outside ASCII or with a prefix.
6. Abstract types of a `.c6i`. Those of a module type come with functors.
7. C headers. Still missing: tags (`struct c::stat`), unions, bit-fields, enum types, function pointers, `volatile`, functions defined in a header, macros that are not constant numbers, and the search paths of a build configuration.
8. Floating types: `float` and `double`. Still missing: `long double`, the decimal and complex types, and the conversions that `SPEC.md` leaves unspecified.
9. Generics.
10. Functors.

A construct that parses but is not implemented yet is an error that says so.

## Command line

`c6c` has a subcommand for each thing it does (`parse`, `resolve`, `check`, `build`, `run`). It is to be made much more like clang's: `c6c main.c6 -o main`, `-c`, `-fsyntax-only`, `-O2`. This is not done, and which options it takes is not decided.

## Interfaces

The compiler writes no interface files. Compiling a module parses and elaborates the interfaces it includes, directly or indirectly, from source, and reads the bodies of the generic functions and functors it uses.

- An interface is a plain value with no links to a syntax tree, so that it can be cached in a file later if builds are measurably slow.
- A module with no `.c6i` has its `.c6` as its interface. A dependent parses the whole file and uses its declarations, without checking its function bodies.
