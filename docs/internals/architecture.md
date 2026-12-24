# Architecture

The plan for the whole compiler. Only the phases up to the AST exist so far.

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

## Order of work

A thin slice goes through every phase to a running program first. Features are then added one at a time, each through every phase and with end-to-end cases.

1. The slice: functions, `int` and `bool`, locals, `if`, `while`, calls, `extern`, two files joined by `#include` with a `.c6i` for one of them, and the C backend.
2. Structs and pointers.
3. Abstract types.
4. C headers.
5. Generics.
6. Functors.

A construct that parses but is not implemented yet is an error that says so.

## Interfaces

The compiler writes no interface files. Compiling a module parses and elaborates the interfaces it includes, directly or indirectly, from source, and reads the bodies of the generic functions and functors it uses.

- An interface is a plain value with no links to a syntax tree, so that it can be cached in a file later if builds are measurably slow.
- A module with no `.c6i` has its `.c6` as its interface. A dependent parses the whole file and uses its declarations, without checking its function bodies.
