# C6 design draft

Status: first draft, 2026-12-24. The name is a placeholder. Syntax in the examples is provisional; the decisions are in the prose.

## Goals

- An evolution of C23: same expressions, statements, types, layout and calling convention.
- ABI compatible with C in both directions. Not a source superset.
- An OCaml-style module system: structures, signatures, functors.
- Fix the well-known problems: null, untagged unions, NUL-terminated strings, cleanup, error handling.
- Borrow from Zig and C3 where they have already solved something.

## Non-goals

- No preprocessor and no textual inclusion.
- No Zig-style comptime where types are values. Generics come from functors.
- No macros or reflection in the first version (see Deferred).

## C compatibility

- C headers are imported directly by the compiler. No bindings step.
- Any non-generic module can be emitted as a C header.
- Every type has a layout expressible in C, so emitted headers need no opaque blobs.
- Generic modules have no symbols. Only their instantiations do.

## Parsing

The grammar is context free: the parser never needs to know whether a name is a type.

- A statement that can parse as a declaration is a declaration. `T * x;` always declares `x`.
- Declarators cannot be parenthesised. `T (x);` is always a call.
- There is no C cast syntax. Conversions are written `x as T`.
- The operand of `sizeof` is parsed as type-or-expression and resolved during name resolution.

## Modules

A structure groups types, functions and constants. A signature describes what a structure exposes. This is the `.h`/`.c` split made into a checked language feature.

```c
module type Stack {
    type t;
    t new(void);
    void push(t* s, int x);
    int? pop(t* s);
}

module ArrayStack : Stack {
    type t = struct { int[] items; usize len; };
    ...
}
```

- Ascribing a signature hides everything not in it.
- A type left abstract in a signature is abstract to the type checker only. Its size and alignment are still known to the compiler, so it can be held by value.

### Functors

A functor is a module parameterised by modules. It is monomorphised at each application.

```c
module Vec(T : Sized) { ... }
module IntVec = Vec(Int);
```

- An application bound to a name is a concrete module with predictable symbol names, and can be exported to C.
- The argument's signature is the constraint, checked at the functor definition, not at instantiation.

### Methods

`x.f(a)` is sugar for `M.f(x, a)`, where `M` is the module that defines the type of `x`. There is no other dispatch and no separate method namespace.

## Types

### Pointers and null

- `T*` is never null. `T*?` may be null and must be checked before dereference.
- `T*?` has the same representation as a C pointer.
- Pointers in imported C headers are `T*?` unless the header says otherwise, e.g. `_Nonnull`.
- `nullptr` is the only null constant.

### Function pointers

A function `int f(int x)` has type `int(int)`. A function pointer is a postfix `*` on that type.

```c
int(char[] msg, int code)* cb = handler;
int(int)*? maybe_cb = nullptr;
```

Parameter names in the type are optional. `foo(a, b) * c;` is a declaration under the declaration-wins rule.

### Slices and strings

- `T[]` is a pointer and a length. Indexing is bounds checked.
- String literals are `const char[]`. They are still NUL-terminated in storage, so passing a literal to C is free.
- Converting an arbitrary slice to `char*` for C is explicit.

### Enums with payloads

Plain C enums are unchanged. An enum whose cases carry data is a tagged union, laid out as a C struct of a tag followed by a union.

```c
enum Shape {
    Circle(float radius),
    Rect(float w, float h),
    Empty,
}
```

is equivalent to this C (exact names depend on the symbol naming scheme):

```c
enum Shape_Tag { Shape_Circle, Shape_Rect, Shape_Empty };

struct Shape {
    enum Shape_Tag tag;
    union {
        struct { float radius; } Circle;
        struct { float w; float h; } Rect;
    };
};
```

### Switch

`switch` keeps C's syntax with two changes: each case breaks automatically at the end of its body, and a case can bind the payload of an enum.

```c
switch (s) {
    case Circle(r):  area = 3.14159f * r * r;
    case Rect(w, h): area = w * h;
    case Empty:      area = 0;
}
```

is equivalent to this C:

```c
switch (s.tag) {
    case Shape_Circle: { float r = s.Circle.radius; area = 3.14159f * r * r; break; }
    case Shape_Rect:   { float w = s.Rect.w; float h = s.Rect.h; area = w * h; break; }
    case Shape_Empty:  { area = 0; break; }
}
```

- There is no implicit fallthrough, for any switch, including over integers.
- `fallthrough;` as the last statement of a case continues into the next case, as in Go. It cannot fall into a case that binds a payload.
- Consecutive case labels with no body between them share one body: `case 1: case 2: ...`. Cases that bind payloads cannot be grouped this way.
- A switch over an enum must cover every case or have a `default`.

## Defer

`defer` follows the C defer technical specification: block scoped, runs in reverse order at scope exit, reads variables when it runs, and its body cannot jump out.

## Error handling

In the Zig/Rust style: errors are values, a function's type says whether it can fail, and there is a short form for propagating to the caller. Deferred statements run on propagation. The exact form is open (see Open questions).

## Compile time

- Constant evaluation is C23 `constexpr`.
- The target and build flags are exposed as constants in a built-in `Target` module, resolved before anything else.

### Conditional compilation

`[[cfg(expr)]]` on a declaration, statement, member or enumerator removes it when `expr` is false. `expr` is a `constexpr` bool that may only refer to `Target`.

Platform-specific code is selected per module:

```c
module Os : OS = switch (Target.os) {
    case Os.Linux:   LinuxOs;
    case Os.Windows: WindowsOs;
    default:         [[error("unsupported target")]];
};
```

- A `switch` in a module binding is evaluated at compile time. Only the selected arm is resolved and type checked, so other arms may refer to things that do not exist on this target.
- The selected module is checked against the signature, so callers cannot depend on platform-specific extras.
- A `switch` on a constant inside a function is an ordinary switch: every arm is type checked on every target.
- There is no statement-level compile-time branch. Platform-specific code goes in a selected module.

## Deferred

- Compile-time function evaluation beyond `constexpr`.
- Compile-time reflection over types.
- Macros. If added, semantic and hygienic as in C3, not token based.

Nothing in the first version may depend on these. In particular, formatted printing uses C variadics with a compiler-checked format string.

## Open questions

1. Error handling form: a dedicated error union as in Zig, or an ordinary `Result` enum plus a propagation operator as in Rust. What the operator is, given `?` is taken by nullable types.
2. Is `T?` allowed for non-pointer `T`, and what is its layout.
3. Lightweight generic functions inferred at the call site, or functors only.
4. How files map to modules, and whether signatures live in separate interface files.
5. Switch details: what an explicit `break` inside a case means, and whether payload bindings are copies or references.
6. A sentinel-terminated slice type for the C boundary, as in Zig, or only explicit conversion functions.
7. Method call sugar when the receiver is a value and the function takes a pointer: take the address automatically or not.
8. Symbol naming scheme for modules and functor applications.
9. Which conversions `as` allows, and whether the unsafe ones get a separate spelling.
10. Which other C features are dropped: implicit conversions, `goto`, untagged unions outside C interop.
11. Mutability default: C's `const` opt-in, or immutable by default.
