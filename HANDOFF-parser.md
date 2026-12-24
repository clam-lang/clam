# Handoff: C6 lexer and parser

## Goal

Implement, in OCaml, a lexer and parser for C6 that turn a `.c6` or `.c6i` file into an AST with source positions and good error messages. Name resolution is the next stage and is not part of this task, but the AST must leave it possible (see Ambiguity).

## Read first

- `AGENTS.md`: how code, tests and process work in this repo. The build is not set up yet; creating `dune-project`, `flake.nix` and `.envrc` after `~/dream` is the first step of this task.
- `SPEC.md`: the language as a delta against C23. Sections 1 to 6, 8 and 10 hold the grammar. Where it is silent, C23 (ISO/IEC 9899:2024) applies.
- `DESIGN.md`: decisions and rationale. If the two disagree, `DESIGN.md` is right and `SPEC.md` has a bug.
- `examples/wordcount/`: a sample program. It was written before several decisions and may not match the spec everywhere; treat a mismatch as a finding, not as a spec.

## Scope

In: tokens, the full grammar for types, declarations, expressions, statements, modules, module types, functors, macro invocations and the module `switch`; error recovery good enough to report more than one error per file.

Out: name resolution, type checking, importing C headers (parse `#include "x.h"` as a macro invocation and stop), macro expansion, code generation.

## Where C habits will mislead you

- There are no declarators. A declaration is a whole type, then names: `int* a, b;` is two `int*`. A declared name is never parenthesised, so `T (x);` is a call.
- Type suffixes are postfix and read left to right (`Node*?`, `void(Event* ev)*[]`), except that a run of adjacent brackets is in C order: `int[3][4]` is 3 arrays of 4, `int[][3]` is a slice of `int[3]`. `T[*]` takes its length from the initializer.
- `const` is placed as in C, including after a suffix: `char* const`.
- A function type is `R(P1, P2)`; a function pointer is `R(P1, P2)*`. Parameter names in it are optional.
- The grammar is context free: never ask whether a name is a type. A statement that can parse as a declaration is one. `T * x;`, `foo(a, b) * c;` and `a < b > c;` are declarations.
- No cast syntax, no `as` operator, no `->`, no comma operator, no `goto`, no `typedef`, no tags in native code. Conversion is the macro `#as(T, x)`.
- `.` is member access and method call; `::` is for paths and for explicit type arguments in expressions, `f::<int, auto>(x)`. In an expression, `<` after a name is always less-than. In a type, `Vec<Vec<int>>` splits `>>`.
- `switch` is structured: `case` and `default` sit only directly inside the braces, each case body is a block, labels can be stacked, and `fallthrough;` is a statement. A `case` label holds an expression; `case rect(r):` and `case rect(*r):` are parsed as expressions and given meaning later.
- A label names only a loop or a `switch`. `break L;` and `continue L;` exist.
- `if` and `switch` take C2y declaration forms: `if (int n = f(); n > 0)` and `if (T*? p = g())`.
- A braced initializer is an expression wherever one is allowed, not only after `=`: `return { .x = 1 };`, `f({ 1, 2, 3 })`. `(T){ ... }` is still a compound literal.
- Slicing is `xs[a..b]` with either bound optional. `..` exists only there. `1..2` lexes as `1`, `..`, `2`.
- `?.` is a token unless a digit follows, so `a?.5:b` keeps its C meaning.
- `#name` is one token, with no space, and `#` may be followed by a keyword so that `#if` lexes. An invocation is `#name`, `#name "string"` or `#name(args)`, where each argument is an expression or a type. Invocations appear as expressions, statements, declarations and module expressions.
- A name in backticks is an identifier, never a keyword.
- String literals: `"..."`, `c"..."`, and the C23 prefixes. `c` combined with another prefix is not decided; reject it.
- C tags need a keyword and a module path: `struct libc::stat`.

## Ambiguity the AST must carry

The operand of `sizeof` and `typeof`, and each macro argument, may be a type or an expression. For a bare name, a path, or `name[expr]`, the parser cannot tell. Keep both readings, or one neutral node, and let name resolution choose.

## Errors that name a replacement

`typedef` (use `type`), `goto` (labeled `break` and `continue`, `defer`), `as` (`#as`), `->` (`.`), `[[fallthrough]]` (`fallthrough;`), and `#define`, `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif`, `#undef`, `#pragma`.

## Rejected for now

`_Atomic`, `_Generic`, `_BitInt`, variadic function definitions, flexible array members, variable-length arrays, the comma operator. Bit-fields, `volatile`, `restrict` and `alignas` are kept as in C23.

## Rules for this task

- Do not edit `DESIGN.md` or `SPEC.md`. If the spec is ambiguous, contradicts itself, or cannot be parsed as written, stop guessing and report it with the section and an example.
- Anything marked **Unspecified** in `SPEC.md` is undecided. Do not pick an answer; reject the construct or report it.
- Work in your own worktree and commit as you go, as `AGENTS.md` says. Do not push or open a pull request.

## Report back

- What parses, with the tests that show it.
- Every place the spec was unclear or wrong, with section and example.
- Every place `examples/wordcount` does not match the spec.
