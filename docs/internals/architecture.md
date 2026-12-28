# Architecture

The plan for the whole compiler. Every phase exists, those from `modules` on for the steps that are done only (see "Order of work"). The backend still writes one C file for each module and compiles them together.

```
source -> lex -> parse -> CST/AST
  -> modules    module-level names, aliases, signatures, functor headers, module switches
  -> resolve    names in bodies bound to symbols
  -> interface  what other modules may depend on
  -> check      types, coercions, narrowing, inference, members and method calls
  -> lower      to Core, a small typed IR, still generic
  -> mono       ascribed modules replaced by what they are made from, generics and functors instantiated
  -> backend    one C file per module
  -> link
```

- `modules` comes before `resolve` because resolving `counts::Map` needs the contents of `coll::sorted_map(word_ord)`, and a module switch needs `target::os` evaluated.
- Backends are pluggable and take monomorphised Core. The first emits C; LLVM is the eventual one. Core does not depend on C: it states what an operation does and does not inherit C's undefined behaviour.

## Core

Core is structured: blocks, `if`, `loop`, `switch` and `break` to a named block, with mutable locals whose address can be taken. Clam has no `goto`, so this expresses every function. The LLVM backend will emit locals as stack slots and leave SSA to `mem2reg`.

- `lower` removes sugar: `for`, `while` and `do` become `loop`, method calls become calls, and coercions and bounds checks are explicit.
- `defer` bodies are copied to each exit from their scope, innermost first, after a return value is computed. `check` makes the copies, as what is known differs at each exit. Which ones run at an exit is known from the source. If the copies get too big, exits can share one copy and switch on a saved destination.
- A type is stored in a value or a place only where its parts do not give one: on a null, a global variable, a member and a cast, for example. `Core_type` works out the others, from the value or the place alone. So a backend never has to look a type up, and a stored type can seldom disagree with what it is stored on.
- `Core_check` checks that these types agree: both sides of a comparison or an assignment, arguments with their parameters, and what is stored on a node with the structs and the imports. It is for mistakes in the compiler, so it runs only with `-fverify-intermediate-code`, a flag of `clamc` and `clam` that clang has for LLVM's code. The test cases are always run with it. It also checks that a local is in scope and is used as it was declared, and that a `Temporary` gets its value once, before it is read, on every path (`flow`), and that nothing points to it. That a `Variable` has a value where it is read is not checked, and neither is that a label is in scope.
- `Core_text` prints Core for `clamc --emit-core`, the tests of `lower` and the errors of `Core_check`, in Clam's syntax where Clam has the same thing. It prints every block that is in the tree. `%4` is a local that `lower` made, or a variable for the array of a slice, `x%1` is one of several things called `x`, `main::S@38` is one of several types called `S`, `stack::Stack` is an abstract type, and `l2` is a label. `p->a` is exactly `(*p).a`. A value is built with Clam's compound literal: `(int[2]){1, 2}`, and `(int[]){.ptr = p, .len = n}` for a slice. What Clam has no syntax for is written like a macro, as `#check_index(i, 3)` and `#tag(s)`, which no function can be called. `editors/tree-sitter-clam-core` is the grammar of this text. What a module defines is not listed among its imports.
- There is no control-flow graph. If something needs one (our own optimiser, a native backend, coroutines, lifetime analysis), it is built from Core after `mono`.

## Order of work

A thin slice goes through every phase to a running program first. Features are then added one at a time, each through every phase and with end-to-end cases.

1. The slice: functions, `int` and `bool`, locals, statements, calls, `extern`, two files joined by `#include` with a `.clmi` for one of them, and the C backend.
2. Structs and pointers.
3. Every integer type, with casts.
4. Arrays and slices.
5. `const` and string literals.
6. Abstract types of a `.clmi`. Those of a module type come with functors.
7. C headers.
8. Floating types.
9. Function pointers.
10. Enums and enum unions.
11. Module aliases.
12. Module types and ascription.
13. Functors, with `mono`. Until step 15 an argument is a module in a file of its own, or an application.
14. Generics.
15. Modules written inside a file, `module m { ... }`.

A construct that parses but is not implemented yet is an error that says so. What is missing from the steps that are done, and known bugs, are GitHub issues.

## Command line

There are two programs. `clamc` turns one module into one C file and starts no other program. `clam` finds the modules of a program and has ninja run `clamc` and `cc` on each, and creates packages (see [build.md](build.md)). `clamc` has clang's `-o`, `-fsyntax-only`, `-I` and `-D`, the last two for C headers only. Other flags take clang's name if it has one. The optimisation options, such as `-O2`, are not decided.

## Interfaces

The compiler writes no interface files. Compiling a module parses and elaborates the interfaces it includes, directly or indirectly, from source, and reads the bodies of the generic functions and functors it uses.

- An interface is a plain value with no links to a syntax tree, so that it can be cached in a file later if builds are measurably slow.
- A module with no `.clmi` has its `.clm` as its interface. A dependent parses the whole file and uses its declarations, without checking its function bodies.
