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
- A type can appear in an emitted header only if its layout is specified. Layouts that are not specified yet, such as non-pointer optionals, are not ABI safe.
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

module array_stack : Stack {
    type t = struct { int[] items; usize len; };
    ...
}
```

- Ascribing a signature hides everything not in it.
- A type left abstract in a signature is abstract to the type checker only. Its size and alignment are still known to the compiler, so it can be held by value.

### Functors

A functor is a module parameterised by modules. It is monomorphised at each application.

```c
module type Ord {
    type t;
    int compare(t a, t b);
}

module SortedSet(E : Ord) {
    type t = struct { E::t[] items; };
    void insert(t* set, E::t x) { ... E::compare(x, set.items[i]) ... }
}

module int_ord {
    type t = int;
    int compare(int a, int b) { ... }
}

module int_set = SortedSet(int_ord);
```

- There is no separate system of bounds. The parameter's signature is the bound: the functor body may use exactly what the signature declares, and is checked against it at the definition, not at instantiation.
- A functor that needs nothing from its element type takes the minimal signature: `module type Any { type t; }`, `module Vec(E : Any) { ... }`.
- An application bound to a name is a concrete module and can be exported to C. Symbol names are unspecified for now.

### Methods

`x.f(a)` is sugar for `m::f(x, a)`, where `m` is the module that defines the type of `x`. There is no other dispatch and no separate method namespace.

If the function takes a pointer and `x` is a value, its address is taken automatically, as in Go: `s.push(1)` is `array_stack::push(&s, 1)`. `x` must be addressable.

### Files

- Module paths are written with `::`, as in `net::tcp::connect(addr)`. `.` is only for fields and method calls, so a local variable never hides a module.
- `foo.c6` is the module `foo`. Its contents are the module body, with no `module` wrapper. Module names are lower case.
- A directory is a module whose members are the modules inside it: `net/tcp.c6` is `net::tcp`.
- `foo.c6i`, if present, is that module's signature. Its contents are implicitly a module type, as with OCaml's `.mli`.

## Types

### Pointers and null

- `T*` is never null. `T*?` may be null and must be checked before dereference.
- `T*?` has the same representation as a C pointer.
- Pointers in imported C headers are `T*?` unless the header says otherwise, e.g. `_Nonnull`.
- `nullptr` is the only null constant.

### Optionals

`T?` is allowed for any `T`. It is a wrapper type, like Rust's `Option<T>`, so it nests: `T??` is a different type from `T?`.

The only layout guarantee is that `T*?` has the same layout as `T*`, with null as the empty value. The same holds for function pointers. The layout of any other optional is unspecified for now, so it is not ABI safe and cannot appear in a declaration exported to C.

### Function pointers

A function `bool is_even(int x)` has the function type `bool(int)`: return type, then parameter types. A function pointer is a postfix `*` on that type.

```c
bool is_even(int x) { ... }
void log_error(char[] msg, int code) { ... }

bool(int)* pred = is_even;
void(char[] msg, int code)* on_error = log_error;
float(double)*? convert = nullptr;                    // nullable

void sort(int[] xs, bool(int a, int b)* less);        // as a parameter
bool(int)* find_predicate(char[] name);               // as a return type
void(Event* ev)*[] handlers;                          // slice of function pointers

type Handler = void(Request* req, Response* res)*;    // named
```

- Parameter names in the type are optional.
- A function's name used as a value is a pointer to it.
- A function type without the `*` is not a value type, as in C. It has no size and cannot be the type of a variable, parameter, field or return value. It only appears as what a function pointer points to.
- `foo(a, b) * c;` is a declaration under the declaration-wins rule.

### Slices and strings

- `T[]` is a pointer and a length. Indexing is bounds checked.
- String literals are `const char[]`. They are still NUL-terminated in storage, so passing a literal to C is free.
- Converting an arbitrary slice to `char*` for C is explicit.

### Enum unions

Plain C enums and unions are unchanged. An `enum union` is a tagged union: the body is an ordinary union body, and the compiler adds and maintains the tag. A case with no data has type `void`.

```c
enum union Shape {
    float circle;
    struct { float w; float h; } rect;
    void empty;
};

Shape s = { .rect = { 2, 3 } };
```

is equivalent to this C (exact names depend on the symbol naming scheme):

```c
enum Shape_Tag { Shape_circle, Shape_rect, Shape_empty };

struct Shape {
    enum Shape_Tag tag;
    union {
        float circle;
        struct { float w; float h; } rect;
    };
};
```

The tag is an enum and follows C23's rules for one: `int`-compatible by default, or a fixed underlying type. As in C23, the fixed type must be an integer type and cannot itself be an enum.

```c
enum union Shape : uint8_t { ... };    // one-byte tag
```

### Switch

`switch` keeps C's syntax with two changes: each case breaks automatically at the end of its body, and a case can bind the payload of an enum union.

```c
switch (s) {
    case circle(r): area = 3.14159f * r * r;
    case rect(r):   area = r.w * r.h;
    case empty:     area = 0;
}
```

is equivalent to this C:

```c
switch (s.tag) {
    case Shape_circle: { float r = s.circle; area = 3.14159f * r * r; break; }
    case Shape_rect:   { typeof(s.rect) r = s.rect; area = r.w * r.h; break; }
    case Shape_empty:  { area = 0; break; }
}
```

- There is no implicit fallthrough, for any switch, including over integers.
- `fallthrough;` as the last statement of a case continues into the next case, as in Go. It cannot fall into a case that binds a payload.
- Consecutive case labels with no body between them share one body: `case 1: case 2: ...`. Cases that bind payloads cannot be grouped this way.
- A switch over an enum or enum union must cover every case or have a `default`.
- Payload bindings are copies, like any other C binding.
- An explicit `break` in a case exits the switch, as in C. To leave an enclosing loop, name it, as in C2y's named loops (N3355):

```c
outer: for (usize i = 0; i < n; i++) {
    switch (xs[i]) {
        case 0:  break outer;
        default: total += xs[i];
    }
}
```

## Other changes from C

- `type T = <type>;` replaces `typedef`. It is an alias, as `typedef` is.
- There are no implicit conversions. Conversions are written with `as`.
- `as` never does anything unsafe. Reinterpreting a pointer as another pointer type, removing `const`, and converting between integers and pointers each get a separate spelling.
- Untagged unions stay in the language, for interop.
- `const` is unchanged: everything is mutable unless declared `const`.

## Defer

`defer` follows the C defer technical specification: block scoped, runs in reverse order at scope exit, reads variables when it runs, and its body cannot jump out.

## Error handling

Not designed yet. The working assumption is result-style error handling: errors are values, a function that can fail says so in its return type, and there is a short form for propagating an error to the caller, which runs deferred statements. Zig's error union with `try` is the leading candidate.

## Compile time

- Constant evaluation is C23 `constexpr`.
- The target and build flags are exposed as constants in a built-in `target` module, resolved before anything else.

### Conditional compilation

`[[cfg(expr)]]` on a declaration, statement, member or enumerator removes it when `expr` is false. `expr` is a `constexpr` bool that may only refer to `target`.

Platform-specific code is selected per module:

```c
module os : OS = switch (target::os) {
    case target::OS_LINUX:   linux_os;
    case target::OS_WINDOWS: windows_os;
    default:                 [[error("unsupported target")]];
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
- Destructuring a struct payload in a switch case: `case rect({w, h}):`.
- An existing enum as the tag of an enum union: `enum union Shape : ShapeKind`.

Nothing in the first version may depend on these. In particular, formatted printing uses C variadics with a compiler-checked format string.

## Open questions

1. Error handling: the result type and its syntax, what an error is (any enum, or a member of a global set as in Zig), the layout (one candidate: a plain enum with zero reserved for success), and whether to take `catch` and `errdefer`.
2. Optionals: how one is checked and unwrapped, and whether `?` after a type following `as` is the optional or the conditional operator (`x as T ? a : b`).
3. Lightweight generic functions inferred at the call site, or functors only.
4. Whether signatures and functors are lower case like modules. The examples capitalise them for now.
5. A sentinel-terminated slice type for the C boundary, as in Zig, or only explicit conversion functions.
6. Symbol naming scheme for modules and functor applications.
7. Conversions: what `as` does when an integer does not fit the target type or a float is out of range (truncate, trap, or two spellings), and how the unsafe conversions are spelled.
8. Enum unions: how a `void` case is constructed.
9. Whether anything stays implicit: lossless integer widening, `T*` to `T*?`, adding `const`.
10. Whether `goto` stays.
