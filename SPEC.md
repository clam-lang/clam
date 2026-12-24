# C6 specification

Status: skeleton. Nothing below is written yet except the conventions and the list of unspecified points.

## Conventions

- This document is a delta against C23 (ISO/IEC 9899:2024). C23 applies except where a section says otherwise.
- Each section states what is removed from C23, what is changed, and what is added.
- New and changed syntax is given as grammar rules.
- `DESIGN.md` holds the decisions and their rationale. Where the two disagree, `DESIGN.md` is right and this document has a bug.
- A point that has not been decided is marked **Unspecified** where it arises and listed at the end. It is never filled in by guessing.

## Outline

1. Lexical elements: keywords added and removed, `::`, `..`, `#name`, string prefixes, header names.
2. Types: predeclared types, pointers and optionals, arrays, slices, function pointers, structs and `void`, enums, enum unions, type identity.
3. Declarations: `type`, variables, functions, type parameters, `extern`, attributes, `constexpr`.
4. Expressions: precedence table, `as`, coercions, literals, struct values, slicing, method calls, type arguments.
5. Statements: `switch`, `fallthrough`, named loops, `defer`, declarations in conditions.
6. Modules: files and interfaces, `#include`, module types, matching a module against a module type, functors, name resolution.
7. Generics: type parameters, inference, instantiation.
8. Macros: invocation forms, built-in macros.
9. C interoperation: importing headers, tags, macros in headers, `[[export]]`, `main`.
10. Conditional compilation: `[[cfg]]`, the `target` module, module selection.

## Unspecified

Syntax:

- Operator precedence and associativity of `as`, `..`, `::` and postfix `?`.
- What may appear at the top level of a `.c6` file and of a `.c6i` file.
- Where attributes may appear.

C23 features not yet kept or dropped:

- Variadic function definitions (`...`, `va_list`).
- Bit-fields, flexible array members, variable-length arrays.
- `volatile`, `restrict`, `_Atomic`, `alignas`, `_Generic`, `_BitInt`.
- The comma operator.

Semantics inherited from C by default:

- Signed integer overflow: undefined as in C, wrapping, or a trap.
- What a failed bounds check does.
- Strict aliasing.
- Reading an uninitialised variable.

Rules stated loosely in `DESIGN.md`:

- How a module is checked against a module type.
- Name resolution, given that declarations are order independent.
- Exactly when the type of a braced initializer is known from context.
- Which namespace modules and module types live in.

Open questions carried from `DESIGN.md`:

- Error handling.
- Optionals: narrowing rules, unwrapping by assertion, defaults, the empty value for a non-pointer optional, and `x as T ? a : b`.
- A NUL-terminated slice type.
- Lossy numeric conversions.
- Integer promotion, and the type of a literal with no context.
