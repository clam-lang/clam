# Clam specification

Status: first draft of all ten sections.

## Conventions

- This document is a delta against C23 (ISO/IEC 9899:2024). C23 applies except where a section says otherwise.
- Each section states what is removed from C23, what is changed, and what is added.
- New and changed syntax is given as grammar rules.
- `DESIGN.md` holds the decisions and their rationale. Where the two disagree, `DESIGN.md` is right and this document has a bug.
- A point that has not been decided is marked **Unspecified** where it arises and listed at the end. It is never filled in by guessing.

## Outline

1. Lexical elements: keywords added and removed, `::`, `..`, `#name`, string prefixes, raw identifiers.
2. Types: predeclared types, pointers and optionals, arrays, slices, function pointers, structs and `void`, enums, enum unions, type identity.
3. Declarations: `type`, variables, functions, type parameters, `extern`, attributes, `constexpr`.
4. Expressions: precedence table, casts, coercions, literals, struct values, slicing, method calls, type arguments.
5. Statements: `switch`, named loops, `defer`, declarations in conditions.
6. Modules: files and interfaces, `#include`, module types, matching a module against a module type, functors, name resolution.
7. Generics: type parameters, inference, instantiation.
8. Macros: invocation forms, built-in macros.
9. C interoperation: importing headers, tags, macros in headers, `[[export]]`, `main`.
10. Conditional compilation: the `target` module, module selection.

## 1. Lexical elements

C23 6.4 applies with the changes below.

### Removed

- Translation phase 4 and everything that exists only for it: preprocessing directives, macro replacement, the *preprocessing-token* category and *pp-number*. Source text is divided directly into tokens. A backslash at the end of a line still splices it to the next, as in C23 (translation phase 2).
- The keywords `typedef` and `goto` appear in no grammar rule. They stay reserved, and using one is an error that names its replacement.
- *header-name* (6.4.7). A file is named by a string literal (section 6).
- The punctuator `##` (and its digraph `%:%:`), which has no use without the preprocessor.

### Changed

- `#` does not start a directive and its position on a line means nothing. `#` begins a *macro-name* token, which starts a macro invocation (section 8).
- `void` stays a keyword. It denotes the empty struct type (section 2).
- A *floating-constant* does not include a final `.` that is immediately followed by another `.`. `1..2` is the three tokens `1`, `..` and `2`.
- An unprefixed string literal is not NUL-terminated. The types of string literals are given in section 4.
- Where a type argument list is open, a `>>` token closes two lists, as if it were two `>` tokens (section 7).
- `::` is already a punctuator in C23, where it appears only in attributes. It is also used in module paths (section 6) and before explicit type arguments in expressions (section 4).

### Added

Keywords:

```
keyword: one of, in addition to C23
    defer  loop  module  type  using
```

`_Defer` is another spelling of `defer`, as `_Bool` is of `bool`.

Punctuators:

```
punctuator: one of, in addition to C23
    ..  ??
```

Macro names:

```
macro-name:
    # identifier
    # keyword
```

No white space may separate the `#` from the name. The form with a keyword exists so that `#if` and `#else` are tokens; no macro has such a name (section 8).

Raw identifiers:

```
identifier: in addition to C23
    ` identifier `
    ` keyword `
```

A raw identifier is an identifier with the spelling between the backticks, and is never a keyword. `` `x` `` and `x` are the same identifier. It is how a name imported from a C header is written when it is spelled like a keyword, such as a struct member called `type`.
String literals:

```
string-literal:
    encoding-prefix(opt) " s-char-sequence(opt) "
    c " s-char-sequence(opt) "
```

The second form is a C string literal. The C23 prefixes `u8`, `u`, `U` and `L` are kept. **Unspecified**: whether `c` combines with an *encoding-prefix*, and whether adjacent string literals are concatenated when their prefixes differ.

## 2. Types

C23 6.2.5 (types) and 6.7.3 (type specifiers) apply with the changes below. C23 writes a type as specifiers plus a declarator wrapped around the declared name. Here a type is written whole, before the name.

### Removed

- Declarators (6.7.7) and type names built from abstract declarators (6.7.8). `char buf[4096]`, `int (*f)(int)` and `int *p, q` are not valid.
- Tags in native code. `struct name { ... }` does not declare anything, and `struct name` refers only to a tag from a C header (section 9).
- `typedef`. A type is named with `type` (section 3).
- Incomplete array types. `T[]` is a slice.
- Conversion of an array to a pointer to its first element (6.3.2.1).
- `(void)` as an empty parameter list.
- Compatible and composite types (6.2.7) for native types. Two types are either the same or different (see Type identity).

### Grammar

```
type:
    type-specifier
    const type
    type const
    type *
    type ?
    type [ ]
    type [ constant-expression ]
    type [ * ]
    type ( parameter-type-list(opt) ) attribute-specifier-sequence(opt)

type-specifier:
    void
    a C23 arithmetic type, such as unsigned long
    type-name
    struct-or-union { member-declaration-list(opt) }
    enum enum-type-specifier(opt) { enumerator-list ,(opt) }
    enum union enum-type-specifier(opt) { member-declaration-list }
    struct-or-union tag-name
    enum tag-name
    typeof-specifier

parameter-type-list:
    parameter-type
    parameter-type-list , parameter-type
    parameter-type-list , ...

parameter-type:
    type identifier(opt)
```

- *type-name* is a possibly qualified name with optional type arguments (sections 6 and 7). *tag-name* is given in section 9. *enum-type-specifier* and *typeof-specifier* are C23's.
- The postfix forms apply left to right: `void(Event* ev)*[]` is a slice of pointers to functions, and `Node*?` is an optional pointer. A run of adjacent `[N]` and `[]` suffixes is the exception and reads as in C, outermost first: `int[3][4]` is an array of 3 arrays of 4 `int`, `int[][3]` is a slice of `int[3]`, and `int[3][]` is an array of 3 slices.
- `const` is placed as in C. Before or after a *type-specifier* it qualifies that type: `const char*` and `char const*` are pointers to `const char`, and `const char[]` is a slice of `const char`. After a `*`, `[]`, `[N]` or `?` it qualifies that level: `char* const` is a `const` pointer to `char`, and `char* const*` is a pointer to one. A `const` optional pointer is `char*? const`, and `char* const?` is an error.
- The type in a *type-definition* cannot itself be `const` or `volatile`, though C allows it in a `typedef`: `type T = const int;`, `type T = char* const;` and `type T = const int[3];` are errors. What it points to can be, as in `type T = const char*;` or `type T = const char[];`. The name of a C `typedef` keeps the qualifiers that C gave it.
- `volatile` is C23's, and is placed where `const` can be. Each read and write of what is `volatile` happens, once and in the order of evaluation (section 4). An initializer is a write, and `++x` does not read `x` again after it. A copy of what is `volatile` is not.
- `restrict` is C23's (6.7.4), and is placed where `const` can be. It qualifies a pointer to an object, which can be optional, or an array of such pointers: `int* restrict p` and `int*? restrict p`. On any other type it is an error, such as a pointer to a function, a slice or an abstract type. The compiler does not check that a program keeps the promise.

### Predeclared types

- `void` is the empty struct type (see Structs and `void`).
- `long double` is C23's, with the size and precision that the target's C compiler gives it. It is a type of its own even where it has the values of `double`.
- `size_t`, `ptrdiff_t`, `intptr_t`, `uintptr_t`, `int8_t` to `uint64_t`, and the character types `char8_t`, `char16_t`, `char32_t` and `wchar_t` are declared in every module without an include. Each is the same type as the one C's headers declare.
- These type names are not keywords. They are declared in the prelude, whose names are in a scope that encloses every module, and a declaration in a module or block may shadow one. The prelude declares nothing else. **Unspecified**: how it is defined.

### Pointers

- A value of type `T*` is never null. C23's null pointer conversions (6.3.2.3) do not apply to it.
- `T*?` is a pointer that may be null. It has the representation of the C pointer type `T*`, with the null pointer as the empty value.
- `nullptr` is the only null pointer constant. `0` and `(void*)0` are not.
- `void*` is a pointer to the empty struct, and C's pointer to `void` is the same type. `*p` is then `{}`. An index into a `void*`, a slice of one and arithmetic on one are errors that say to convert it to a `char*` first.

### Optionals

- `T?` is an optional `T`: either a value of type `T` or nothing. `T` must be a pointer or a function pointer type. An optional of any other type, including a slice or another optional, is an error.
- `T?` has the size, alignment and representation of `T`, with the null pointer as the empty value, written `nullptr`.
- **Narrowing**: a local variable or parameter of type `T?` that is not `volatile` and whose address is never taken is read as a `T` wherever every path to that point has found that it is not null, and has not assigned to it since. It is found not to be null by a condition: `p` or `p != nullptr` being true, or `!p` or `p == nullptr` being false, also as an operand of `!`, `&&` or `||`. So after `if (p == nullptr) return;`, `p` is a `T`.
- A narrowed variable has type `T` in every use except as the target of an assignment: `auto q = p;` declares a `T`.
- Nothing else is narrowed. A member is first copied to a variable: `if (Node*? n = p.next)`.

### Arrays

- `T[N]` is an array of `N` elements of type `T`. `N` is an integer constant expression greater than zero, as in C23.
- An array is a value. It can be assigned, passed as an argument and returned, and each of these copies it. An array and its elements are `const` together, as in C23, and a copy of a `const` array need not be `const`.
- An array converts implicitly only to a slice (section 4).
- `T[*]` is an array whose length is the number of elements in its initializer: `int[*] a = { 1, 2, 3 };` declares an `int[3]`. With designators it is one more than the largest index, as in C23 (6.7.11). It is valid only as the type of a declaration that has an initializer.

### Slices

- `T[]` is a slice: a pointer to the first of a run of `T` and the number of elements. For a slice `xs` these are `xs.ptr` and `xs.len`.
- Indexing a slice checks the index against `xs.len`.
- A slice does not convert to a pointer, and nothing follows its last element.
- A slice has the layout of the C struct `struct { T* ptr; size_t len; }`. `xs.len` has type `size_t`.
- `xs.ptr` has type `T*` and is never null. An empty slice has a pointer that must not be dereferenced.
- A braced initializer whose expected type is `T[]` is a list of elements. It creates an unnamed array of that many `T` and yields a slice of the whole of it. The array has the storage duration of a C23 compound literal (6.5.3.6): static outside any function, otherwise automatic in the enclosing block. `{}` yields an empty slice.
- A slice is made from a pointer and a length by a library function, not by a braced initializer.
- **Unspecified**: whether `xs.ptr` and `xs.len` can be assigned to, or have their address taken.

### Function types and function pointers

- `R(P1, P2)` is the type of a function that takes `P1` and `P2` and returns `R`. `R()` takes no parameters. A parameter name in a function type has no meaning.
- A function type is not the type of any value. It has no size, and it appears only as the type a function pointer points to.
- A function type is not qualified: `const`, `volatile` or `restrict` on one is an error. The type that defines an abstract type (section 6) cannot be a function type.
- A `restrict` on a parameter itself is a part of the function type, where C23 drops it (6.7.7.4). Two function types are the same only if the same parameters are `restrict`, so `int(int* restrict, int)` and `int(int*, int)` differ. An argument of a call converts to the type of the parameter without its `restrict`, as any copy of a pointer does. A function that a C header declares has a `restrict` on a parameter itself in its type when every declaration of it, in the headers that the file reaches, has that `restrict`, and none there otherwise. The headers that a file reaches are those that it imports, and those that the modules that it includes import, and so on. A function type in a header that is not the type of a declared function, as in a typedef, a member of a struct or a parameter, has a `restrict` on a parameter itself as it is written. A parameter of a declared function that is a pointer to a function has such a `restrict` where every declaration has it. An array parameter written `int a[restrict]` has no `restrict`.
- A type is a *subtype* of another in these cases, and if they are the same:
  - `T*` of `T*?`;
  - `T* restrict` of `T*`, for a parameter itself;
  - a pointer to a place with an alignment, of a pointer to a place of the same type with a smaller one (see Imported declarations);
  - a function type of one that has as many parameters, and `...` in both or in neither, if its result is a subtype of the other result, and each parameter of the other is a subtype of its own parameter;
  - `F*` of `G*`, and `F*?` of `G*?`, if the function type `F` is a subtype of `G`. One pointer can do several of these at once.
- What a pointer points to, if it is not a function, and the elements of a slice or an array are otherwise the same. So `int(int*?)**` is not a subtype of `int(int*)**`. `const`, `volatile`, `void*`, a slice with another alignment, and numbers give no subtype, so `int(const int*)*` does not convert to `int(int*)*`.
- A pointer to a function coerces to a pointer to a supertype, as `int(int*?)*` to `int(int* restrict)*` and `int*()*` to `int*?()*`. Any other difference is an error: ``mismatched types``. The matching of a module against a module type, and of a `.clm` against its `.clmi`, follows the same rule: the function is a subtype of the member (see Ascription). A redeclaration in one file compares the types exactly.
- A `const` or `volatile` on a parameter itself, or a qualifier on the result itself, is not a part of the function type, and is a warning there (see Redeclaration).
- `R(P1, P2)*` is a pointer to such a function, and is never null. `R(P1, P2)*?` may be null and has the representation of the C function pointer.

### Structs and `void`

- A struct or union type is written `struct { ... }` or `union { ... }`, with no tag. Each member is declared as a type followed by a name.
- A member that is a `struct { ... }` or `union { ... }` with no name is C23's anonymous member: its members are named as if they were members of what it is in. In a braced initializer they are given by name, or together as the value of the anonymous member: `{ .key = 1 }` or `{ { .key = 1 } }`.
- A bit-field is C23's: `unsigned int ready : 1;`. Its type is an integer type, `bool` or an enumerated type. That a value stored in it is one it can represent is checked (see Checks), where C23 keeps the low bits: `f.mode = x & 7` keeps them. An integer is checked before it converts to the declared type, so 256 fails for an `unsigned char mode : 3`, though its low 8 bits are 0. With a cast, `f.mode = (unsigned char)x`, the result of the cast is what is checked. A floating value converts first, which has a check of its own. A read has the declared type. It has no address. One with no name is padding, and `: 0` starts a new unit.
- A bit-field of an enumerated type must have room for every enumerator. As in C compilers, it is laid out as unsigned if the type has no fixed underlying type and no negative enumerator, and otherwise as its underlying type: one bit is enough for `enum { OFF, ON }`, but not for `enum : int { OFF, ON }`, where it holds only -1 and 0.
- `struct {}` is valid. It has size 0 and exactly one value, written `{}`.
- `void` denotes one empty struct type, as if every module contained `type void = struct {};`. It is a complete object type of size 0, but `sizeof(void)` is an error, as is `sizeof` of an expression of that type. A variable, member or parameter may have type `void`.
- A member of size 0 takes no space in its struct or union.
- A value of size 0 cannot be passed to or returned from a C function by value (section 9). A result of `void` is C's own.

### Enums

Enumerations are C23's, with or without a fixed underlying type, but are written without a tag, and are types of their own:

- An enumerator has the type of its enum, and not an integer type. Inside the body that declares it, it has an integer type, as in C23 (6.7.3.3): the fixed underlying type if there is one. If not, one that is given a value has type `int` if that has the value, and otherwise the type of the expression: `B` in `enum { A = 3000000000, B = 0 - A }` is -3000000000. One that is not has the type of the enumerator before it, or a larger one of the same sign if that does not have the value. The enumerators are declared in the scope the body is in.
- An enum has every value of its underlying type in C23, and here only those of its enumerators.
- There is no coercion between an enum and any other type. A cast converts an enum to an arithmetic type and `#to_enum` an integer to an enum (section 4).
- An enum is not an operand of an arithmetic or bitwise operator, `++`, `--` or a compound assignment, nor an index. Two values of one enum are compared with any comparison operator, and an enum is a condition, as in C23.
- The value of an enumerator is an integer constant expression. A `bool` is not an integer there.
- At module level, the value of an enumerator can name an enumerator below it in the same body, as any module-level name can be used before it appears (section 3): `FIRST` in `enum { FIRST = SECOND - 1, SECOND = 5 }` is 4. In a block, as in C23, it cannot. A value that depends on itself is an error.
- With no fixed type the underlying type is the first of `int`, `unsigned int`, `long` and `unsigned long` that has the value of every enumerator.

### Enum unions

- `enum union { ... }` is a tagged union. Its body is a union body. Each member is a case.
- A case must have a name, so an anonymous member cannot be one.
- A case that carries no data is declared with type `void`.
- The type has the layout of a C struct whose first member is the tag and whose second is an anonymous union of the cases, in the order written.
- The tag has an enumerated type with one enumerator for each case, in the order written, numbered as C23 numbers enumerators with no initializer.
- With no *enum-type-specifier* the tag type is compatible with `int`. With one, it has that underlying type, which must be an integer type and not an enumeration.
- The tag always identifies the case that was last stored.
- A case is read only by a `switch` that binds it (section 5). `.` does not apply to an enum union, and the tag is not a member. A case is stored by assigning a whole value, as in `s = { .rect = { 2, 3 } };`.
- A payload is modified in place through a pointer binding, `case .rect(*r):` (section 5).

### Type identity

`type` (section 3) gives a name to a type and never creates one. Replacing a name with the type it stands for never changes the meaning of a program. Whether two types are the same depends on how each is written.

- Structural: `T*`, `T?`, `T[]`, `T[N]` and `R(P)*`. Two of these are the same type when they have the same form and their parts are the same. The qualifiers of what a pointer or a slice points to are a part of its type: `const int*` and `int*` differ. Those of a variable or a member are not a part of the type of its value.
- Generative: `struct { ... }`, `union { ... }`, `enum { ... }` and `enum union { ... }`. Each body in the source is a type different from every other, whatever its members.

The identity of a generative type is the position of its body in the source, together with the module arguments of every functor that encloses it, the type arguments of the definition it belongs to, and, for a body in a module type, the declaration that ascribes a module to it, such as `module m : S = a;`. Applying one functor to the same arguments twice therefore gives the same types.

A body used without a name, as in `struct { int x; } p;`, has a type that cannot be written anywhere else.

The identity of a type imported from C is given in section 9.

## 3. Declarations

C23 6.7 applies with the changes below.

### Removed

- `typedef`, tags and declarators (section 2).
- `static` on anything but a local variable. It does not control visibility; a module's interface does (section 6).
- Linkage (6.2.2). Whether a native entity can be used from another module is decided by the module's interface, and whether it has a C symbol is decided by `[[export]]` and `extern` (section 9).
- Tentative definitions (6.9.2).
- The requirement that an entity is declared before it is used, for declarations at module level. **Unspecified**: name resolution (see the list at the end).

### Grammar

```
declaration:
    type-definition
    variable-declaration
    function-declaration
    function-definition
    module-declaration
    using-declaration
    static_assert-declaration
    attribute-declaration

type-definition:
    attribute-specifier-sequence(opt) type identifier type-parameters(opt) = type ;
    attribute-specifier-sequence(opt) type identifier type-parameters(opt) ;

variable-declaration:
    attribute-specifier-sequence(opt) storage-class-specifiers(opt) type variable-list ;

variable-list:
    variable
    variable-list , variable

variable:
    identifier
    identifier = initializer

function-declaration:
    attribute-specifier-sequence(opt) extern(opt) function-header ;

function-definition:
    attribute-specifier-sequence(opt) function-header compound-statement

function-header:
    type identifier type-parameters(opt) ( parameter-list(opt) ) attribute-specifier-sequence(opt)

parameter-list:
    parameter-declaration
    parameter-list , parameter-declaration

parameter-declaration:
    attribute-specifier-sequence(opt) type identifier(opt)

type-parameters:
    < identifier-list >
```

- *module-declaration* and *using-declaration* are given in section 6. *initializer*, *static_assert-declaration*, *attribute-declaration* and *attribute-specifier-sequence* are C23's.
- Every name in a *variable-list* has the type written before the list. `int* a, b;` declares two variables of type `int*`, where C declares a pointer and an `int`.
- A function definition cannot be variadic in the first version: a *parameter-list* does not end in `...`. A variadic function imported from C can still be called.

### Declaration or expression

The grammar does not depend on whether a name is a type.

- A statement in a block is a declaration when it begins with a *type*, then an identifier, then `=`, `;` or `,`. Otherwise it is an expression statement. `T * x;` declares `x`, `foo(a, b) * c;` declares `c` with a function pointer type, and `a < b > c;` declares `c`.
- Only the beginning decides. What follows is then read as the rest of a declaration, and it is an error if it is not one: `a ? b = c : d;` begins as a declaration of `b` with type `a?` and is an error at the `:`. No valid program is lost, as an assignment is not an expression (section 5).
- A statement that begins with a token only a declaration can begin with, such as `int`, `const`, `struct`, `type` or `static`, is a declaration.
- The same rule decides whether the first clause of a `for` and the header of an `if`, `switch` or `while` (section 5) hold a declaration.
- A declared name is never in parentheses. `T (x);` is a call.
- A function is not declared or defined in a block, where C23 allows a declaration. `a * b(c);` is an expression.
- At module level every item is a declaration.

### Name spaces

Types, functions, variables, enumeration constants and type parameters share the name space of ordinary identifiers (6.2.3). The tag name space holds only tags imported from C (section 9). Modules have a name space of their own, and so do module types (section 6).

### Type definitions

- `type N = T;` makes `N` a name for the type `T`. It is the only way to name a type. `N` and `T` are the same type (section 2).
- `N` is in scope in `T`, so a type may refer to itself: `type Node = struct { int value; Node*? next; };`. A struct, union or enum union must not contain itself, and as in C23 (6.7.7.3) the element type of an array must be complete, also behind a pointer: a member `Node[3]* next;` of `Node` is an error, and `Node[] next;` is not.
- With *type-parameters*, `N` is a generic type (section 7).
- The form without `= T` declares an abstract type. It is valid only in a module type or a `.clmi` file (section 6).

### Variables

- A variable is declared by its type, then its name, then an optional initializer.
- `static` is valid only on a variable declared in a block, where it means what it means in C23.
- A local variable may be declared with no initializer, and must be assigned before it is used, as in Rust: `int n; if (c) n = 1; else n = 2;`. Using it is an error where some path to that point has not assigned to it. It is assigned as a whole: assigning to a member or an element of it first, or taking its address, is a use. **Unspecified**: how a variable is left uninitialized on purpose.
- A variable at module level must have an initializer, except one that is only declared, in a `.clmi` or with `extern`.
- There is no zero initialization (C23 6.7.11). A braced initializer must give a value to every member of a struct and every element of an array. The one exception is `{}` for an array, a struct or a union whose type has a *zero value*: every element or member then has its own. The zero value of a number is 0, of `bool` `false`, of an optional pointer null, and of an enumerated type the value 0, if one of its enumerators has it. An array has one if its elements do, and a struct or a union if every member does. No other type has one.
- A declaration has one storage class specifier, and has none twice. The pairs that C23 allows (6.7.2) are the exceptions, such as `static constexpr`, `constexpr auto` and `static thread_local`: ``duplicate `constexpr` specifier`` and ``cannot combine `constexpr` with `extern` ``. An `auto` beside another one has to stand for the type: `constexpr auto N = 2;` is valid, and `constexpr auto int N = 2;` is an error. On a function, `constexpr` is no storage class, as in C++, but it is not repeated either.
- `constexpr` and `auto` are C23's. A declaration with no type but `auto` declares one variable, which has an initializer and is not in scope in it.
- The initializer of a variable declared at module level is a constant expression. No code runs before `main`.
- A braced initializer takes its meaning from the declared type (section 4).

### Functions

- A function is declared by its return type, its name and its parameters. It is declared at module level or in a module type, never in a block.
- A function with no parameters is written `f()`. `f(void)`, which is the same in C, is an error that says to write `f()`.
- With *type-parameters*, the function is generic (section 7).
- In a function whose return type is `void`, `return;` means `return {};`, and reaching the end of the body returns `{}`.
- A function type or an array type written as a parameter type is not adjusted to a pointer (6.7.7.4). An array parameter is passed by value, and a parameter cannot have a function type.
- In a function with any other return type, the end of the body must not be reachable, or it is an error. This includes `main`, where C23 returns 0 (5.1.2.3.4).
- The end of a block is reachable when the end of each of its statements is. The end of a statement is taken to be reachable, except for:
  - one that always evaluates a call of a `noreturn` function (see Attributes);
  - `return`, `break` and `continue`;
  - a `loop`, or a loop whose controlling expression is missing or is a constant expression that is true, when no `break` that can be reached leaves it;
  - an `if` with an `else`, when neither branch's end is reachable;
  - a `switch` with a `default`, when no `break` that can be reached leaves it and the end of the last case body is not reachable.
- `main` is the program's entry point and has the C symbol `main` (section 9).

### `extern`

`extern` on a function declaration with no body, or on a variable declaration with no initializer, declares a function or variable defined outside the program's native code, under exactly that name as a C symbol. With a body or an initializer it is an error, where C23 ignores the `extern`. It is not used for anything declared by an imported header.

A module must not declare a name with `extern` and also declare or define it without. A name that a module's `.clmi` declares must be `extern` in both files or in neither.

Two `extern` declarations of one name that a module sees must have the same type, whether they are used or not. A module sees those in its own files, and those that a module it includes shows, which are what that one sees. One in a module type declares nothing by itself and does not count. An abstract type, or a struct, union or enum of a module that is given a module type, is the same as any other here, unless the module knows its definition. The error is reported in the first module that sees both. If a module uses two declarations of one name, they must also have the same type with every abstract type replaced by its definition.

### Redeclaration

A module must not declare a variable twice in one file: `int x; int x;`, which C23 allows as tentative definitions (6.9.3), is an error. A function may be declared again and is defined once.

The declarations of a function in Clam agree on all that a caller can see. This holds for those in one file, for the declaration in a `.clmi` and the definition in its `.clm`, where the `.clmi` counts as the first, and for a member of a module type and the function of a module that is checked against it, where the member counts as the first (see Ascription). Each later declaration is compared with the first. What an imported header declares keeps C23's rules (6.2.7, 6.7.7.4).

- The types agree, where C23 asks only that they be compatible: ``` `f` redeclared with a different type```.
- `constexpr` and `extern` agree (see `constexpr` and `extern`).
- `restrict` on a parameter itself, as in `int* restrict out`, is in every declaration in one file or in none, as it is a part of the type (see Function types and function pointers): ``` `f` redeclared with a different type```. A declaration in a `.clm` can leave out a `restrict` that the `.clmi` has, as its type can be a subtype of the one there (see Ascription), and then agrees exactly with the first declaration in the `.clm`.
- Each parameter has the same name in every declaration, or no name in any: ``` `f` redeclared with a different name for a parameter```.
- `const` or `volatile` on a parameter itself only concerns the body, and need not agree. In a declaration without a body it is a warning: ``` `const` on a parameter has no effect in a declaration without a body```. A qualifier of the elements of an array parameter counts as one of the parameter.
- `const`, `volatile` or `restrict` on the result itself is a warning, with or without a body: ``` `const` on the result of a function has no effect```.
- The same holds for a parameter and the result of a function type, which has no body: `void(const int)*` is a warning, ``` `const` on a parameter of a function type has no effect```, and so is `const int(int)*`, ``` `const` on the result of a function has no effect```. `void(const int*)*` is not, as its `const` is about what the pointer points to.
- The attributes `noreturn`, `nodiscard` and `deprecated` of a function, and `nodiscard` and `deprecated` of anything else that is declared more than once, are on the first declaration. They hold for all. A later one can leave them out and must not add one: ``` `f` redeclared with a new `nodiscard` attribute```. A module and its module type follow another rule (see Attributes).
- `inline` and `_Noreturn` are to agree too, once they are implemented.

### Attributes

Attribute syntax is C23's (6.7.13). Clam has the attributes of C23, and `[[export("name")]]` (section 9). A name with `__` around it is the same attribute, and `[[_Noreturn]]` is `[[noreturn]]`. The keyword `_Noreturn` is not implemented yet. Any other attribute, with or without a prefix, is an error, where C23 ignores it: ``cannot find attribute `nodiscrad` ``. Attributes in a C header are not concerned.

| Attribute | Argument | Where |
|---|---|---|
| `deprecated` | a string literal, or none | the definition of a type, a variable, a parameter, a function, a member, an enumerator, a case of an enum union, a module, a functor, a module type |
| `nodiscard` | a string literal, or none | a function, the definition of a struct, a union, an enum or an enum union, and an abstract type |
| `noreturn` | none | a function |
| `maybe_unused` | none | as `deprecated`, and a label of a statement |
| `unsequenced`, `reproducible` | none | after the parameters of a function or of a function type |
| `fallthrough` | none | a declaration of its own in a `switch` (section 5) |

- Any other place is an error: ``misplaced `noreturn` attribute``. So is an argument that the table does not have. An attribute that is written twice for one declaration is a warning.
- An attribute before a declaration of several variables is for each of them. After a name, where C23 allows one too, it is an error, except for an enumerator.
- `maybe_unused`, `unsequenced` and `reproducible` have no effect. They are no part of a type, and need not agree between declarations.

**`deprecated`.** Each use of the name is a warning, ``use of deprecated function `f` ``, with the text. A value in a braced initializer that is for a deprecated member is a use of it, also without its name. A use in a declaration that is `deprecated` itself is none. A second name, as in `module b = a;` or `type B = A;`, is a use of the first, and is not deprecated by it. A name that a `using` brings in is not used there, and a module in the path of the `using`, or after `using module`, is.

**`nodiscard`.** A call is a *nodiscard call* if it names a function with the attribute, or if the type of its result is one with it. A warning is given if its result is ignored: where the call is an expression statement, an expression in the first or the last part of a `for`, an operand after the `?` of a conditional expression in such a place, or what a cast in such a place converts, with or without parentheses. The operand of a cast to `void` is no such place. On a function that returns `void` the attribute has no effect, which is a warning. There is no comma operator, so these are all the places. A function, a struct, a union or an enum of a C header that has `nodiscard` or `warn_unused_result` has the attribute.

**`noreturn`.** What follows a call that names a function with the attribute cannot be reached, if the call is evaluated whenever control reaches it. In such a function a `return`, and an end of the body that can be reached, are errors. A call through a pointer can return. A function that a C header declares as `noreturn`, `_Noreturn` or `__attribute__((noreturn))` has the attribute.

Where a module is matched against a module type (see Ascription), its function must be `noreturn` if the member is. The other attributes need not agree: what counts for a use is what the module type says, if the module is used through one. It is a warning if the module has `deprecated` on a name and the member has not: ``the module type hides that `next` is deprecated``. Two `extern` declarations of one function must both be `noreturn`, or neither. A `.clm` and its `.clmi` follow the rule for a redeclaration instead, and the `.clmi` is the first.

### `constexpr`

Constant expressions and `constexpr` are C23's (6.6, 6.7.2), with `constexpr` functions added as in C++. Nothing else is evaluated at compile time.

- A constant that a function declares has the scope of a variable, and can be used wherever a constant expression is needed. It is a value: it has no storage.
- The type of a `constexpr` constant must have its value exactly, as in C23 (6.7.2), at module level and in a function. `constexpr unsigned all = -1;` is an error, ``constant does not fit in `unsigned int` ``, and so is `constexpr float tenth = 0.1;`, ``constant cannot be represented exactly in `float` ``. The value of a constant of an integer type or `bool` must have an integer type or be a `bool`: `constexpr int two = 2.0;` is an error, `mismatched types`. An infinity and a NaN are in every floating type.
- A floating `+`, `-`, `*` or `/` that is evaluated where a constant is needed must not divide by zero or have a NaN as its result, as in clang: `constexpr double c = 0.0 / 0.0;` is an error, `evaluation of a constant failed`. This holds in a `constexpr` function that runs for it too. A result that is too large is an infinity, as in `1e300 * 1e300`. The initializer of a variable does not have this rule.
- An integer constant expression computes with integers, as in C23 (6.6): a floating literal can be in it only as the operand of a cast to an integer type, as in `(int)2.5`, also in a part that is not evaluated. A floating constant cannot be in it at all. C23 allows `(int)HALF`, for a `constexpr double HALF`, and clang rejects it, as Clam does. `int[(int)(1.5 + 2)] xs;` is an error, `cannot use a floating operand in the length of an array`. A part that is not evaluated must not have a variable, a member, an element, a slice, `*p`, `n++` or a call of a function that is not `constexpr` in it, as in `1 || p.x`: ``attempt to use a non-constant value in a `case` label``. A call of a `constexpr` function whose arguments have none of these is a value there, and the arguments can be floating. A macro of a C header is its value, also if it is no constant expression in C, but a floating macro that divides by zero or gives a NaN is not a constant.
- A `constexpr` constant cannot be `volatile` or `restrict`, as in C23: ``a `constexpr` constant cannot be `volatile` ``.
- `constexpr` may be a specifier of a function declaration.
- A `constexpr` function that a `.clmi` declares is defined there, with its body, and the `.clm` inherits it as it inherits a type that the `.clmi` defines. A declaration without a body there is an error. This is the only function with a body in a `.clmi`.
- A call of a `constexpr` function whose arguments are constant expressions is a constant expression. It is evaluated at compile time where a constant expression is required, and is an ordinary call elsewhere. A call of a function that is not `constexpr` is never a constant expression: ``cannot call non-`constexpr` function `f` in a constant expression``.
- The body of a `constexpr` function can call only `constexpr` functions: ``cannot call non-`constexpr` function `f` in a `constexpr` function``. A call through a pointer to a function is checked when an evaluation reaches it, and one of a function that is not `constexpr` is then an error at the constant: ``cannot call non-`constexpr` function `f` in a constant expression``.
- An evaluation does not compare two pointers to functions with `==` or `!=`, also when both are one function: ``cannot compare pointers to functions in a constant expression``, at the constant. Two names can be one function, as through a module alias, which only `mono` finds out. A pointer to a function is not equal to a null pointer, and a null pointer to a function is equal to one.
- In an evaluation, two pointers to objects compare with `==` and `!=` as in C++ ([expr.eq]). In one object they compare by address, so a struct and its first member, an array and its element 0, and the members of a union are equal. Pointers into two objects are not equal. Where one of them is one past the end of an array, another object may start at that address, so the result is known only when the program runs, and the evaluation is an error.
- Every declaration of a function is `constexpr`, or none is, as its declarations agree on all that a caller sees (see Redeclaration): ``` `constexpr` declaration of `f` follows a non-`constexpr` declaration``` and ``` non-`constexpr` declaration of `f` follows a `constexpr` declaration```.
- In the body, a parameter is not a constant expression, also while a call is evaluated at compile time.
- The value of a `constexpr` constant must not need a call of a function whose body names that constant, itself or through other functions and constants, also if the call does not reach the name: ``cycle detected when evaluating `N` ``.
- The members of a struct, a union or an enum union must not need a call of a function that needs them, itself or through other functions: ``cycle detected when computing the members of `S` ``. A function needs the members of a type if it has a value of it, follows a pointer to it, or indexes a slice of it. A pointer that is only copied, passed or compared does not need them.
- An evaluation that takes more steps than the limit, 1048576 unless `-fconstexpr-steps=N` says otherwise, is an error.
- An evaluation that nests more calls than the limit, 512 unless `-fconstexpr-depth=N` says otherwise, is an error.
- The body must not refer to a variable of a module, and must not allocate. It may use pointers and slices into the objects of the evaluation. The value of a constant expression must not point into those objects.
- A call evaluated at compile time that reaches what a check stops at run time is an error.

## 4. Expressions

C23 6.5 (expressions) and 6.3 (conversions) apply with the changes below.

### Arithmetic

Arithmetic is C23's, on integer types, floating types and `bool`:

- The integer promotions (6.3.1.1) and the usual arithmetic conversions (6.3.1.8) apply. The sum of two `uint8_t` is an `int`, that of a `float` and a `double` is a `double`, and `-1 < 1u` is false.
- A value of any of these types is converted to any other where that is required (6.3.1): by an initializer, an assignment, an argument, a `return`, or a member or element of a braced initializer. So `uint8_t c = a + b;`, `float f = 0.1;`, `int n = l;` and `bool b = n;` are valid. Where C23 leaves the result to the implementation, for a signed integer type that does not have the value, the low bits are kept.
- A floating value converted to an integer type loses its fraction. That the type has the result is checked (see Checks), where C23 leaves it undefined.
- A constant expression that is converted without a cast by one of these, or as the value of a `case`, must fit the type. It is an error if an integer type does not have its value, as in `uint8_t c = 300;` or `int n = 3.7;`, or if it is too large for a floating type, as in `float f = 1e300;`. `(uint8_t)300` converts it. A negative integer also fits an unsigned type if the signed type of the same width has it, so `unsigned all = -1;` and `uint8_t mask = ~0x0f;` are valid. A floating type may round the value, and any number fits `bool`. The value of a `constexpr` constant has a stricter rule (see `constexpr`). The operands of an operator convert as in C23, whether they are constants or not.
- A numeric literal has the type C23 gives it, whatever it is used for (see Literals).

An enum is not one of these types (section 2).

### Removed

- Implicit conversion from `void*` to another pointer type, from an integer constant to a pointer, and from an array to a pointer.
- The `->` operator. `.` is used through a pointer, and `->` is an error that names `.`.
- Assignment as an expression (6.5.17). `=` and the compound assignment operators are not operators. An assignment is a statement (section 5), and one inside an expression is an error.
- The comma operator. A `for` may have a list in its first and last parts (section 5).
- `_Generic`. It is not in the first version and may return.

### Precedence

Existing operators keep C23's precedence and associativity. A cast is at the level of the prefix operators, whose operand it can be:

| Level | Operators | Associativity |
|---|---|---|
| 1 | postfix: `()` `[]` `.` `!` `++` `--`, compound literal | left |
| 2 | prefix: `++` `--` `&` `*` `+` `-` `~` `!` `sizeof` `alignof`, cast `(T)` | right |
| 3 | `*` `/` `%` | left |
| 4 | `+` `-` | left |
| 5 | `<<` `>>` | left |
| 6 | `<` `>` `<=` `>=` | left |
| 7 | `==` `!=` | left |
| 8 | `&` | left |
| 9 | `^` | left |
| 10 | `\|` | left |
| 11 | `&&` | left |
| 12 | `\|\|` | left |
| 13 | `??` | right |
| 14 | `?:` | right |

`..` is not an operator. It appears only between the brackets of a slicing expression, and each bound is an *expression*. `::` joins the parts of a path and is not an operator either. There is no comma operator.

`a ?? b ?? c` is `a ?? (b ?? c)`, and `a ?? b == c` is `a ?? (b == c)`.

### Names and paths

```
path:
    identifier
    path :: identifier

primary-expression: in addition to C23
    path
    path :: < type-list >
    braced-initializer
    macro-invocation

type-list:
    type-argument
    type-list , type-argument

type-argument:
    type
    auto
```

- A *path* names an entity in a module (section 6).
- `path::<T, U>` gives explicit type arguments to a generic function (section 7). In an expression, `<` directly after a name is always the less-than operator.
- A function's name used as a value is a pointer to the function. As in C23 (6.3.2.1), so is what a pointer to a function points to: `f`, `&f` and `*f` are the same value.
- The function in a call is any expression whose type is a pointer to a function: `f(1)`, `(*p)(1)`, `table[i].apply(1)`. It is evaluated before the arguments. A pointer that may be null is not called.
- Pointers to functions are compared with `==` and `!=` only.
- *macro-invocation* is given in section 8.
- `sizeof` and `typeof` of a string literal are errors, since the literal is a slice here and an array in C: `sizeof("hi")` is 3 in C.
- The operand of `sizeof` and `typeof` is parsed as either a type or an expression, and which it is is settled when its names are resolved. A path never refers to a tag: `typeof(libc::stat)` refers to the function `stat`, and `sizeof(struct libc::stat)` to the struct.

### Conversions

`(T)x` is C23's cast (6.5.5). Whether `(` *type* `)` starts one is decided without knowing which names are types:

- If only a type can be written so, as in `(int)`, `(const T)` and `(T*)`, it is a cast, or a compound literal if `{` follows.
- If it could be an expression too, as in `(T)` and `(m::T)`, it is a cast when a token follows that starts an operand and cannot continue an expression: a name, a literal, `~`, `sizeof`, `alignof`, a *macro-name*, or a `!` with one of these after it. It is also one when another cast or a compound literal follows, by these rules: `(T)(U)x`, `(T)(int)-1`, `(T)(U){ 1 }`.
- `(a * (b))`, `(f(a * b))` and `(a < b > (c))` are always expressions. As types they would be function types, which nothing can be cast to. In `sizeof`, `typeof` and the other places that take a type or an expression, this form is an expression too: a function type is written there with a `type` declaration, as `type F = T*(U);`.
- `(T)(x)` is otherwise a call, and is a cast if `T` names a type. It then takes one operand. It is an error if a postfix operator follows, as in `(T)(x).y`, which C23 reads as `(T)((x).y)`. That includes `(T)(U)(x)`, which is written `(T)((U)(x))`.
- In anything else, as `(T)-x`, `(T)+x`, `(T)*x` and `(T)&x`, the parentheses are an expression. It is an error if `T` names a type, and the cast is written `(T)(-x)`.

A cast has C23's semantics:

- Between arithmetic types it makes the conversion that an assignment would (see Arithmetic): `(uint8_t)300` is 44 and `(int)3.7` is 3. An enum converts to an arithmetic type as a value of its underlying type.
- It converts any object pointer type to any other, any pointer to a function to any other, and an integer to a pointer and back, as C23 does (6.3.2.3). It can remove `const`, `volatile` and `restrict`. A cast between pointers to functions that removes a `restrict` on a parameter itself of the function is a warning: ``casting `int(int* restrict)*` to `int(int*)*` drops `restrict` from parameter 1``. One that adds it is not.
- `(void)x` evaluates `x` and discards it.
- What coerces to `T` can be converted to it.
- It never removes a check for null: a pointer that may be null, or an integer, converts only to a type that may be null too. `(int*)malloc(n)` is an error, written `(int*?)malloc(n)` and then tested, or `(int*)malloc(n)!`. An address is `((Reg*?)0x40000000)!`. The same holds for pointers to functions, and for a pointer that is behind another, so an `int*?*` does not convert to `int**`. What a function takes and returns is not compared, and `void*` says nothing of what it points to.

`#to_enum(T, x)` converts `x`, of any integer type, to the enum `T`. That an enumerator of `T` has the value is checked (see Checks), and is an error at compile time where `x` is a constant expression. A cast does not convert to an enum.

### Coercions

A coercion is a conversion the compiler inserts. These are all of them, besides those between arithmetic types (see Arithmetic):

| From | To |
|---|---|
| `T*` | `T*?` |
| `R(P)*` | `R(P)*?` |
| `F*` | `G*`, where the function type `F` is a subtype of `G` (see Function types and function pointers) |
| `T` | `T` with `const`, `volatile` or `restrict`, at any level of a pointer or slice type where C23 allows it |
| any object pointer type | `void*` |
| any optional object pointer type | `void*?` |
| `T[N]` | `T[]` |

- `nullptr` has type `nullptr_t` and converts to any optional pointer or optional function pointer type.
- A pointer does not convert to `bool` without a cast, where C23 converts it (6.3.1.2): `bool ok = p;` is written `bool ok = p != nullptr;`. It is a condition as in C: `if (p)`, `!p`.
- A coercion is applied to an initializer, the right operand of an assignment, an argument, the operand of `return`, and a member or element of a braced initializer, when the type required there differs from the type of the expression.
- Coercions chain: any number may be applied in a row. `int*` coerces to `void*?`, and so does `int*?`.

### Literals

- A numeric literal and a character constant have the type C23 gives them (6.4.4), whatever they are used for: `5` is an `int`, `3000000000` a `long`, `0.1` a `double`, `0.1f` a `float` and `'a'` an `int`. `long x = 0xffffffff + 1;` is 0, `double half = 1 / 2;` is 0, and with `float x = 0.1;`, `x == 0.1` is false.
- `"hello"` has type `const char[]`. It is a slice of 5 elements with static storage duration, and no NUL follows it.
- `c"hello"` has type `const char*` and points to the 6 bytes of a C23 string literal, including the terminating NUL.
- A string literal with an encoding prefix is likewise a slice with static storage duration and no terminator. `u8"..."` has type `const char8_t[]`, `u"..."` `const char16_t[]`, `U"..."` `const char32_t[]` and `L"..."` `const wchar_t[]`.
- `u8'a'` is a `char8_t`, `u'a'` a `char16_t`, `U'a'` a `char32_t` and `L'a'` a `wchar_t`, as in C23 (6.4.4.5). A character constant must be one character that is one element in the encoding of its prefix (see below), so `'ab'`, `'é'`, `u8'é'` and `u'😀'` are errors, also where C23 leaves the value to the implementation. `u'é'` is 233.
- The text is encoded as UTF-8, or as UTF-16 or UTF-32 for elements of 16 or 32 bits. A numeric escape gives one element, whose type must have its value. An escape sequence that C23 does not list is an error.

### Braced initializers

A braced initializer is an expression where its type is known from context: as an initializer, the right side of an assignment, the operand of `return`, or an argument for a parameter whose type is known. Its meaning follows the type:

| Type | Meaning |
|---|---|
| struct | members, as in C23, but every one must be given. `{}` zeroes the struct, if it has a zero value (section 3) |
| union | exactly one member: `{ .m = 1 }`, or `{ 1 }` for the first, as in C23. `{}` zeroes the union, if it has a zero value (section 3) |
| `T[N]` | elements, as in C23, but every one must be given. `{}` zeroes the array, if its elements have a zero value (section 3). `{ 0 }` for a longer array is an error that names `{}` |
| `T[]` | elements of an unnamed array (section 2) |
| enum union | exactly one designated case: `{ .rect = { 2, 3 } }` |
| empty struct, `void` | `{}` |

Where the type is not known it is written first, as a C23 compound literal: `(Point){ .x = 1, .y = 2 }`. The type is known in the places above, for a value inside another braced initializer, and for the second and third operands of a `?:` that is itself in such a place: `Point p = c ? { 1, 2 } : q;`. It is not known anywhere else, such as in `auto p = { 1, 2 };` or beside `==`.

### Comparisons and logical operators

The operators `<`, `>`, `<=`, `>=`, `==`, `!=`, `!`, `&&` and `||` give an `int`, 0 or 1, as in C23.

As C23 has it for pointers (6.5.10, 6.5.16), the operands of `==` and `!=`, and the second and third of `?:`, may have different pointer types when one coerces to the type of the other, which is then the type of both. Where one side of a `?:` is a `T*` and the other is `nullptr`, the type is `T*?`. The same holds for a function pointer. A `T*` can be compared to `nullptr` with `==` and `!=`. It is never equal to it, and there is a warning.

Where a type is required of a `?:`, it is required of both the second and the third operand.

### Conditions

The controlling expression of `if`, `while`, `do`, `for` and `?:`, and the operands of `!`, `&&` and `||`, may have arithmetic, pointer or optional type. An optional is true when it holds a value.

### Evaluation order

Operands and arguments are evaluated from left to right, where C23 leaves the order open (6.5.1). A compound assignment reads its target before it evaluates its right side.

### Aliasing

The rule of C23 6.5.1 on the types through which an object may be accessed does not apply. Pointers of any types may point to the same object.

### Checks

A program is built in one of three modes: Debug, ReleaseSafe or ReleaseFast. In Debug and ReleaseSafe these are checked:

- signed integer overflow, which includes dividing the smallest value of a type by -1, and the remainder of that division;
- division by zero, and the remainder of it, for integers;
- a shift by a negative count or by one not less than the width of the type;
- a left shift of a signed operand that is negative, or whose result does not fit;
- an index or slice bound that is out of range (see Indexing and slicing);
- a null operand of a postfix `!`;
- a floating value converted to an integer type that does not have the result;
- a value stored in a bit-field that cannot represent it, by an initializer, an assignment, `++` or `--`. An integer is checked before it converts to the type of the bit-field;
- a value that no enumerator has, as the operand of a `#to_enum`, or of a `switch` on an enum that has no `default`. The second can only come from C.

A checked operation whose constant operands make it certain to fail is an error at compile time, in every mode: `1 / 0`, `x / 0`, `x << 32` for an `int`, `xs[3]` on an `int[3]`, or 8 stored in an `unsigned int` bit-field of 3 bits. It is not an error in an operand, a branch or a loop body that a constant condition leaves out, as in `false ? x / 0 : 1`.

A failed check writes the position of its operator, or of the value stored in a bit-field, in the source and its reason to standard error, as in `main.clm:12:9: check failed: division by zero`, and calls `abort`.

- In ReleaseFast none is checked, and the behaviour is undefined, as C23 has it.
- Unsigned arithmetic wraps in every mode, as in C23.
- Floating arithmetic is that of C23's Annex F (IEC 60559) in every mode, and is not checked: `1.0 / 0` is an infinity. `-x` changes the sign of `x` also where it is a NaN, at compile time and at run time. The sign of a NaN that another operation gives, and the payload of any NaN, are not specified, and can differ between the two. Each operation is rounded to its type, so an implementation must not contract `a * b + c` into one operation, as C23 lets it (6.5.1).

### Member access

- `x.m` is the member `m` of the struct or union `x`. For a slice, `x.ptr` and `x.len` are its parts.
- As in C23, a member of a union that is not the one last stored has the value that the stored bytes represent in its type. Nothing checks that they represent one: a `T*` read this way can be null.
- If `x` is a pointer, `.` applies to what it points to, through any number of levels: with `Point** pp`, `pp.x` is `(**pp).x`. An optional pointer is not dereferenced this way.
- There is no optional access. `x?.m` is an error.

### Optional operators

- `p!`, where `p` has type `T?`, is its value as a `T`. That `p` is not null is checked. If `p` has type `T`, `p!` is `p`, and there is a warning. `p != q` and `p!=q` are both the comparison.
- `p ?? q`, where `p` has type `T?`, is the value of `p` if it is not null and otherwise `q`, which is evaluated only then. The type is `T` if `q` is a `T`, and `T?` if `q` is a `T?`. `p` can also have type `T`, as where it was narrowed. The value is then `p`, with type `T`, `q` is a `T` or a `T?` that is never evaluated, and there is a warning.
- In a deferred statement, the warnings on a `p` that is never null are given only if `p` has type `T` at every exit that runs it.

### Indexing and slicing

```
postfix-expression: in addition to C23
    postfix-expression [ expression(opt) .. expression(opt) ]
```

- `xs[i]` is checked on a slice and on an array: `i` must be less than `xs.len`, or than `N` for a `T[N]`. Indexing a pointer is not checked.
- An index, and a bound of a slice, may have any integer type, as in C23. It is not converted first, so a negative one fails the check. A `bool` is not an index, and C's `i[xs]` is an error.
- `xs[a..b]` is the slice of the elements from index `a` up to but not including `b`, and has type `T[]`. It is checked: `a` must not be greater than `b`, nor `b` than the length.
- A missing first bound is 0, and a missing second bound is the length. `xs[..]` is the whole of `xs`.
- An array `T[N]` is sliced the same way, with `N` as the length. A pointer cannot be sliced.
- **Unspecified**: taking a slice of an array that is not an lvalue, such as `make()[..2]`, or converting one to a slice.

### Method calls

`x.f(a)` means `m::f(x, a)`, where `m` is the module that defines the type of `x`.

- `m` is found from the type of `x` with every pointer level removed.
- If the first parameter of `f` is a pointer `T*` and `x` has type `T`, the call is `m::f(&x, a)`, and `x` must be an lvalue.
- If `x` has more pointer levels than the first parameter, it is dereferenced down to the parameter's type, provided that type is still a pointer: with `Vec** x`, `x.push(1)` is `vec::push(*x, 1)`.
- A pointer is never dereferenced to a parameter passed by value. With `Vec* x` and `size_t len(Vec v)`, `x.len()` is an error and is written `(*x).len()`.
- An optional pointer is not dereferenced.
- For `T[]` and `T*`, `m` is a library module for that type constructor: `xs.reverse()` is `slice::reverse(xs)`.
- Nothing else is searched. There is no dynamic dispatch and no separate name space for methods.
- A member is found first. If `x` has a member `f`, `x.f(a)` calls that member as in C23, and is an error if the member cannot be called. The function `m::f` is then reached only by its path.
- `m` depends on the type and never on the name used for it. For a struct, union, enum or enum union it is the module that contains the body. **Unspecified**: which application `m` is when the body is inside a functor, as several can share the type. For an abstract type it is the module that was sealed. An arithmetic type has no `m`, so it has no method calls.

## 5. Statements

C23 6.8 applies with the changes below.

### Removed

- `goto` (6.8.7.2), and labels as jump targets. A label names only a loop or a `switch`.

### Assignment

```
assignment-statement:
    assignment ;

assignment:
    conditional-expression assignment-operator expression
```

- An *assignment-statement* is a statement. *assignment-operator* is C23's: `=` and the ten compound forms. The operands and the effect are those of C23's assignment expression (6.5.17), and there is no result.
- An *assignment* without the `;` may also be the first clause of a `for`, in place of the expression, and the last clause.
- Nowhere else is an assignment allowed. `a = b = c;`, `if (x = y)`, `f(x = 1)` and `int a = b = 1;` are errors.
- `++` and `--` are expressions, as in C23. That assignment is a statement does not change them: `xs[i++]` and `*p++` are valid.

### `switch`

```
switch-statement:
    switch ( selection-header ) { case-clause-list(opt) }

case-clause-list:
    case-clause
    case-clause-list case-clause

case-clause:
    case-label-list block-item-list(opt)

case-label-list:
    case-label
    case-label-list case-label

case-label:
    attribute-specifier-sequence(opt) case expression :
    attribute-specifier-sequence(opt) case case-pattern :
    attribute-specifier-sequence(opt) default :

case-pattern:
    . identifier
    . identifier ( identifier )
    . identifier ( * identifier )
```

- The body of a case is its *block-item-list*. It is a block, with or without braces: a name declared in it is in scope only there. When control reaches the end of the body, it continues at the start of the next case's body, as in C23, or leaves the `switch` if there is none.
- This is an exception to C23, where the braces of the `switch` are one scope and a body can use what an earlier one declares. That is not useful and is easy to get wrong: the `switch` can jump straight to the later case, past the initializer, and the variable then has no value. A variable that several cases share is declared before the `switch`. Only the scope differs: the lifetime of what a body declares outside any inner block ends with the `switch`, as in C23, so a pointer to it can be used after control falls through into the next body.
- A name that an earlier body of the same `switch` declares, and that C23 would find there, is an error in a later body unless it is declared again. It never means a declaration outside the `switch`.
- Several labels before one body share that body.
- When the operand has integer or enumerated type, each `case` expression is an integer constant expression, as in C23.
- A `switch` whose operand has an enumerated type or an enum union type must have a case for every enumerator or case, or a `default`.
- `break;` in a case body leaves the `switch`, as in C23.
- A `case` or `default` label appears only directly inside the braces of its `switch`, never inside a nested statement.

#### Enum unions

When the operand has an enum union type, each `case` label has a *case-pattern*, whose first identifier names a case of that type. A *case-pattern* is valid only there: a label of any other `switch` has an expression.

- `case .c:` selects the case `c` and binds nothing.
- `case .c(x):` also declares `x` in the body, with the type of the payload of `c`, initialised with a copy of the payload. A case of type `void` has no payload to bind.
- `case .c(*x):` declares `x` as a pointer to the payload inside the operand. The operand must be an lvalue. Where it is `const`, so is what `x` points to.
- A label that binds cannot share a body with another label, and control must not fall through into its body.
- Where the operand is `volatile`, the whole of it is read once, and the tag and a copied payload are of that value.
- The case name is looked up among the cases of the operand's type, not in the enclosing scope.

With `Shape s` as in section 2,

```c
switch (s) {
    case .circle(r): area = 3.14159f * r * r; break;
    case .rect(*r):  r.w = 0; break;
    case .empty:     area = 0;
}
```

reads the tag of `s` once and runs the body of the case it identifies.

### `[[fallthrough]]`

`[[fallthrough]];` is C23's (6.7.13.6). It is valid only where the next thing that control reaches is the next case of the innermost `switch`: as the last statement of a case body, or of a block or a branch of an `if` that ends one. It has no effect except on the warning below.

The compiler warns where control can fall through into a case on a path that does not end in `[[fallthrough]];`. Labels that share a body do not fall through.

### Named loops

```
labeled-statement:
    identifier : iteration-statement
    identifier : switch-statement

jump-statement: in addition to C23
    break identifier ;
    continue identifier ;
```

- `break L;` leaves the enclosing loop or `switch` labeled `L`.
- `continue L;` continues the enclosing loop labeled `L`. `L` must label a loop.
- These follow C2y's named loops (N3355).
- As in C23 (6.8.2), a label is used once in a function.

### `loop`

```
iteration-statement: in addition to C23
    loop compound-statement
```

- `loop { ... }` runs its body again and again, until a `break`, a `return` or the end of the program. It is `while (true) { ... }`, which stays valid.
- The braces are required. `loop (n);` is a call in C, so it is an error here and not a loop.
- `break`, `continue` and labels work as in any other loop.

### `defer`

```
defer-statement:
    defer unlabeled-statement
```

`defer` follows the C defer technical specification (ISO/IEC TS 25755, draft N3928).

- The deferred statement runs when the enclosing block is left, however it is left: by reaching its end, or by `break`, `continue` or `return`. A `defer` that control has not reached does nothing.
- The deferred statements of one block run in the reverse of the order in which their `defer` statements were executed.
- A deferred statement reads variables when it runs, not when the `defer` was executed. Its names are those in scope at the `defer`.
- The operand of `return` is evaluated, and converted to the return type, before anything deferred runs. `int n = 1; defer n = 5; return n;` returns 1.
- The deferred statement is a block of its own, so a `defer` in it runs when it ends.
- Control cannot leave a deferred statement by `break`, `continue` or `return`. A loop or a `switch` inside it can be left as usual.
- Nothing deferred runs when the program ends in another way: a call to `exit`, or a failed check.
- The deferred statement has no label. `defer { outer: while (...) { ... } }` is valid.

A deferred statement is checked as if it were written at each exit from its block that control can reach. What must have a value, and what must not be null, is decided there:

```c
int size(FILE*? f) {
    int n;
    defer use(n);           // valid: `n` has a value at both exits
    defer fclose(f);        // error: `f` may be null at the first `return`
    if (!f) { n = 0; return n; }
    n = 1;
    return n;
}
```

The body of a case (above) is a block, so what it defers runs before control falls through to the next case.

The body of an `if`, an `else` or a loop is a block without braces too, as in C23. The compiler warns where a `defer` is all of such a body, as it runs at once: `if (f) defer fclose(f);` closes `f` before the next statement. `defer if (f) fclose(f);` closes it when the enclosing block is left.

### `return`

In a function whose return type is `void`, `return;` means `return {};` (section 3). The operand of `return` may be a braced initializer (section 4).

### `for`

The first part of a `for`, when it is not a declaration, and the last part may each be a list of expressions and assignments separated by commas, evaluated in order:

```c
for (int i = 0, j = n - 1; i < j; i++, j -= 1) { ... }
```

The comma is a separator here, not an operator. The condition is a single expression.

### Declarations in conditions

`for` keeps C23's declaration in its first clause. `if` and `switch` take C2y's declaration forms (N3356), and `while` takes them too:

```
selection-statement: in place of C23's `if` forms
    if ( selection-header ) secondary-block
    if ( selection-header ) secondary-block else secondary-block

iteration-statement: in place of C23's `while` form
    while ( selection-header ) secondary-block

selection-header:
    expression
    declaration expression
    simple-declaration
```

- In `if (int n = read(fd, buf); n > 0)`, the declaration is followed by the condition.
- In `if (FILE*? f = open(path))`, the declared variable is the condition.
- The variable is in scope until the end of the statement, including any `else`.
- Whether the parentheses begin with a declaration is decided as for a statement in a block (section 3): a *type*, then an identifier, then `=`, `;` or `,`. So `if (T x)` is an expression, and an error.
- In a `while`, the declaration is evaluated before each iteration, as the condition is: `while (int c = next(); c != end)` calls `next` before each test. The variable is in scope in the condition and the body, and is a new variable each iteration. In `while (T*? p = next())`, the declared variable is the condition, as for `if`.
- `do` ... `while` does not take a declaration: its header is C23's `( expression )`. The condition comes after the body, where a variable declared in it would not be in scope.

## 6. Modules

C23 has no modules. This section replaces translation units and linkage (5.1.1.1, 6.2.2) and the `#include` directive (6.10.3).

### Grammar

```
module-declaration:
    module identifier module-ascription(opt) { declaration-list(opt) }
    module identifier module-ascription ;
    module identifier ( functor-parameter-list ) module-ascription(opt) { declaration-list(opt) }
    module identifier ( functor-parameter-list ) module-ascription ;
    module identifier module-ascription(opt) = module-expression ;
    module type identifier { declaration-list(opt) }
    module type identifier = module-type ;

module-ascription:
    : module-type

module-type:
    module-type-path
    module-type-path < type-binding-list >
    { declaration-list(opt) }

type-binding-list:
    type-binding
    type-binding-list , type-binding

type-binding:
    identifier = type

functor-parameter-list:
    functor-parameter
    functor-parameter-list , functor-parameter

functor-parameter:
    identifier : module-type

module-expression:
    module-path
    macro-invocation
    module-path ( module-argument-list )
    module-switch

module-argument-list:
    module-path
    module-argument-list , module-path

module-path:
    identifier
    module-path :: identifier

module-type-path:
    identifier
    module-path :: identifier
```

- The forms of *module-declaration* declare a module, a module without its body, a functor, a functor without its body, a module bound to a *module-expression*, a module type, and a module type bound to a *module-type*.
- `module a = b::c;` and `module type A = B;` are aliases. The new name denotes the same module or module type, and replacing it with the full path of that module or module type never changes the meaning of a program. A name for a parameter of a functor, or for a module in one, is not an alias (see Functors below). Neither is `module again = order;` in the module type of a parameter, if that module type declares `order`.
- The *module-path* of `module a = b::c;` sees only what is above the declaration: the modules declared there and the names that a *using-declaration* there brings in. What the `.clmi` declares is above everything in the `.clm`. If the module declares the first name of the path only further down, the path is an error, even where a `using module` above brings in that name. This holds in a module type and in the body of a functor too, also when a parameter or the file around them has a module of that name. This rule is provisional.
- The same holds for a path that names a module type, wherever it is written, so a module type cannot contain itself. The types that a module type mentions can be declared below it, as any type can.
- *module-switch* is given in section 10.
- A functor application appears only as the *module-expression* of a module binding, and each argument is a *module-path*. So an application cannot be used inside a path or as an argument: it must be bound to a name first. It must not be in a module type or a `.clmi`, which declare the module by its module type: `module a : S;`.
- Modules are in one name space and module types in another, both separate from ordinary identifiers. A module, a module type and a variable may have the same name. A module is named only before `::` or in a *module-expression*, and a module type only in a *module-ascription*, a *functor-parameter* or a `module type` declaration.

### Files

- A file `name.clm` is a module. Its contents are the module's *declaration-list*, with no `module` wrapper.
- A file `name.clmi`, if present beside it, is the module's interface. Its contents are the body of a module type, and the module is ascribed that type.
- The interface is part of the module. Every type the `.clmi` defines is in scope in the `.clm` and is not written again there. The `.clm` defines each type the `.clmi` declares abstract and each function it declares, and may declare more, which is private.
- A function defined in the `.clm` must have the same type as its declaration in the `.clmi`.
- The `.clmi` cannot name anything that is declared only in the `.clm`.
- With no `.clmi`, everything in the `.clm` file is visible to other modules.
- A file is never a functor. A functor is declared inside a module.
- Any *declaration* may appear at the top level of a `.clm` file. A function may be declared there without a body, as in C23, if the module also defines it.
- The top level of a `.clmi` file holds what a module type may hold (see Module types).

### `#include`

`#include "name"`, where `name` has no extension, is a *module-expression* that denotes the module in another file.

- `"name"` is looked up relative to the directory of the including file, and may start with `./`. `"<name>"` is looked up in each `-I` directory of the build configuration, in order, and then in the directory of the standard library. The first file found is taken. `"name"` is looked up only beside the including file.
- The module is seen through `name.clmi` if that file exists, and otherwise through `name.clm`.
- A name ending in `.clm` or `.clmi` is an error. A name with any other extension is a C header (section 9).
- A module is identified by the file it resolves to. Every include of that file denotes the same module, with the same types, and the module is compiled once.
- Includes must not form a cycle, where only what an include reads counts: `name.clmi` if that file exists. So a `.clm` file with a `.clmi` can include a module whose `.clmi` includes it. A module cannot include itself, even through its `.clmi`.
- This is the only way to refer to a module in another file. A directory is not a module: `net::tcp` exists only if `net.clm` contains `module tcp = #include "net/tcp";`.

### Module types

A module type lists declarations that a module must provide. It is written in one of three ways, anywhere a module type is expected:

- A path names a declared module type.
- `{ ... }` is a module type written in place.
- `S<N = T>` is the module type `S` with its type `N` defined as `T`. If `S` declares `N` abstract, `T` can be any type. If `S` defines `N`, `T` must have the same definition, as an existing module that is ascribed to `S` must (see Ascription), and `N` is then `T` and not a new type. Several types are given as `S<N1 = T1, N2 = T2>`. `T` is looked up where it is written, and does not see the names that `S` declares.

In a module type:

- `type N;` declares an abstract type. `type N = T;` declares a type together with its definition, which users of the module can see. A function is declared without a body.
- A module type contains declarations only, never function bodies. A module or a functor with a body, `module m { ... }`, is an error in it, and so in a `.clmi`.
- A `constexpr` declaration with its value defines a constant that users of the module can see.
- A variable declared with no initializer is a variable that users can read and assign. The module defines it.
- A module binding, such as `module tcp = #include "net/tcp";`, makes that module a member that users can name. An alias of a module that the module type declares, as `module again = inner;` below `module inner : S;`, is the `inner` of each module that is ascribed to the module type.
- `module m : S;` declares a member `m` with the module type `S`, and not which module it is. The module defines it in any way, and what it defines is checked against `S`. This form is an error outside a module type. In the `.clm`, `m` is what it is defined as: after `module m = a;` it is another name for `a`, with the types of `a` and everything that `a` declares, also in the types that the `.clmi` writes with `m`. An alias of `m` in the `.clmi` follows it. It is an error if a variable or a function that `S` declares is then one of a C header that a functor must not use, as each C file has its own of that. The same holds for a module in `m`, and for what a functor makes that the `.clmi` declares. The `.clm` can also write it with a body, `module m { ... }`, which inherits what `S` defines in full. Neither `m` nor an alias of it can be used in a *module-expression*, a module type or a `using` above the definition of `m`.
- A module inherits what its module type defines in full (a type with its definition, a constant, a module binding): it is in scope in the body, and must not be defined again there. What the module type only declares (an abstract type, a function, a variable) is defined in the body. This holds for a `.clmi` and its `.clm`, for `module m : S { ... }`, and for the body of a functor that has a *module-ascription*.
- A type `N` that is given in `S<N = T>` is not inherited, also if `S` defines it. The body defines it, as the same type as `T`.
- A struct, union, enum or enum union body in a module type gives each ascribed module its own type, different from that of every other module ascribed to the same module type, as in OCaml. In `module m : S = a;` it is also different from the type in `a` that it was matched with. `type N = T;` with any other `T` is `T` itself.

### Ascription

`module m : S { ... }` and `module m : S = ...;` check the module against the module type `S` and give `m` that type.

- Outside `m`, only what `S` declares can be named. Everything else in the module is hidden. A path `m::x` in the body of `m` is one from outside too.
- A type that `S` declares abstract is, outside `m`, a type different from every other type, including the type it is defined as inside `m`. This is how a type distinct from its representation is made.
- Outside `m`, a type that `S` declares abstract is an incomplete type (C23 6.2.5). A pointer to it can be formed, copied and passed. It has no size, so it cannot be the type of a variable or member, the element type of an array or slice, a type argument, or the operand of `sizeof`, and a pointer to it cannot be dereferenced or used in pointer arithmetic. As in C23, a function may be declared with it as a parameter or return type, as `compare` is in `Ord`, but such a function cannot be defined, called or declared `extern` where the type is incomplete (section 9). The same holds for a type that a `.clmi` declares abstract, outside its module, and in the `.clmi` itself.
- A module can define an abstract type as one that another module declares abstract, as in OCaml. It is then incomplete inside the module too.
- As in OCaml, a `.clmi` or a module type must not declare a type twice, even when one of the declarations is abstract.
- The check follows OCaml. For each declaration in `S`, `m` must provide an entity of the same name and kind:
  - for an abstract type, a type with the same number of type parameters;
  - for a function or a variable, a definition with the same type, or for a function a subtype. An `extern` one satisfies a declaration with or without `extern`, and any other only one without. For a `.clmi` and its `.clm`, `extern` must be on both or on neither;
  - for a function of Clam, also the same names of the parameters, or none in both, as for a later declaration of the function (see Redeclaration): the member of `S` counts as the first. This holds wherever a module is checked against a module type: `module m : S = a;`, `module m : S { ... }`, a module that a `.clmi` declares as `module m : S;`, and the argument of a functor. The error is ``` `f` does not name its parameters as in the module type```. The type of the function is a subtype of that of the member (see Function types and function pointers), so it may leave out a `restrict` that the member has, or take a `T*?` where that has a `T*`. Otherwise it is an error, ``` `f` does not have the type that the module type gives it```. A function of a C header is compared by its type alone, which has a `restrict` where every declaration of it has one (see Function types and function pointers);
  - for a functor, a functor with as many parameters whose result matches the declared module type. Each of its parameters must be one that the declared parameter in its place could be an argument for: it may ask for less than that, and not for more. The names of the parameters can differ;
  - for a nested module with a module type, a module that matches it;
  - for a module type, one that is the same: it declares the same names, each with the same kind and type, with the same `restrict` on each parameter, abstract in both or in neither, and `extern` in both or in neither. A type that `S` declares around it is the one that `m` has for it.
- What a module inherits is not checked. In `module m : S = ...;`, and for the argument of a functor, the module already exists, inherits nothing, and must have what `S` defines in full itself: the same type, a constant of the same type and value, and the same module. For a struct, union, enum or enum union body in `S`, it must have a type of the same kind whose members have the same names and types in the same order, or whose enumerators have the same names and values.
- The order of declarations does not matter, and `m` may declare more than `S` lists.

### Functors

`module f(p : S) { ... }` declares a functor: a module with module parameters.

- The body is checked once, where the functor is declared. Inside it, `p` is a module of type `S`, and the body can use only what `S` declares.
- A type that `S` declares abstract is complete inside the body, as `p::Key`: a value of it can be declared, assigned, copied, passed and returned. This does not hold for an abstract type that a functor of `S` makes, as `Set` after `module keys = p::sorted(q);`: it is incomplete in the body, and used behind a pointer.
- Nothing else is known of such a type. It has no operators, and `{}` cannot initialize it, as it may have no zero.
- The body must not declare a function or a variable `extern`: each application has its own functions and variables, and a C symbol is only one. An `extern` function in a module type can take or return an abstract type by value, also a type of a parameter: a module has that module type only if it declares the function `extern` itself, where the type is known and must be one that C passes.
- A functor must not use a `static` variable of a C header, or a `static` function of one that is not `inline`, as each C file has its own of these. It is an error to name one in the body, also through a macro or a `static` pointer to it, and to apply a functor to a module that has one where the module type of the parameter asks for a variable or a function. This goes by the declarations alone: what a function does is not looked at, and it is `inline` if one of its declarations says so. A variable that is `const`, with everything in it, can be used, unless it points to one that is not, or to such a function. Its value is the same in each C file, and its address is not.
- A parameter is in scope in the body, and in the module types of the parameters after it. Two parameters must not have the same name. What the body declares hides a parameter.
- In the body, `module m = p;` declares a module of its own, and not an alias of the parameter `p`. `m` has what `S` declares and nothing else, also in an application. Each type of `m` is the one of `p`, and its functions and variables are those of `p`. As an argument of a functor, `m` is another module than `p`. The same holds for a module in a parameter, as in `module m = p::inner;` if `S` declares `inner` by its module type. If `S` binds `inner` with `=`, `m` is an alias of that module, also where that is a module of another parameter. A name that a *using-declaration* brings in is what its path is.
- If `S` declares a module `order` and has an alias of it, `module again = order;`, then `p::again` is a module of its own. Its types and constants are those of `p::order`, and its functions and variables are its own. So the argument can have another module for `again`, whose types must be those of its `order`. As arguments of a functor, `p::order` and `p::again` are two modules. The same holds at any depth, and for every alias whose path starts at a module of `S`, also at one that is an alias itself. After `module o = x; module again = o;`, `p::again` is a module of its own that has all that `x` has, with the types of `x`. The modules in it are those in `x`. An alias whose path starts at a module that is not of `S`, also at a parameter before `p` or a module of one, is that module.
- In a module type, `module m = p;` and `module m = p::inner;` are errors, also in the module type of a later parameter, and also if a *using-declaration* shortens the path. A path that starts at a module of the body is not. The error names the replacement, `module m : S<Key = p::Key>;`.
- A functor is not a module. It must not be named before `::`, in a `using module`, or where a module is given a module type. `module g = f;` gives it another name.
- Nothing that must be a constant expression can depend on a type that `S` declares abstract: `sizeof(p::Key)` is a value in the body, but not in the length of an array, the value of an enumerator, a `case` or a `static_assert`.
- `f(a)` applies the functor. `a` is checked against `S`, and must provide a complete type for each type that `S` declares abstract. That type must have nothing `const` in it by value, such as a `const` member of a struct, as the body can assign to it. The result is a module of its own for each application, with its own functions and variables.
- The argument sees only what is above the application, as the path of an alias does. A module that the `.clmi` declares must be defined above where the module uses it as an argument, by whatever path, also if that leads through another file which includes this module.
- A body can apply other functors. In an application of `f`, each parameter in the arguments of those is what `f` is applied to, and the modules that they make are separate for each application of `f`. An argument in a body can also be a module of that body that is defined above it, however it is made there, or a module in one.
- A functor can be declared in the body of another functor, `outer`. It is then one of the names of each module `a` that `outer` makes, `a::inner`, and can be applied by that path or by an alias. Its body and the module types of its parameters see what `outer` declares, and the parameters of `outer`. In `a::inner` these are what they are in `a`: a function or a variable of `outer` is that of `a`. A parameter can have the name of a parameter of `outer`, and hides it.
- `a::inner` and `b::inner` make the same types if `outer` was applied to the same arguments for `a` and `b` (section 2). They are two functors all the same, as each uses the functions and the variables of its own module: a `using module a;` and a `using module b;` together make the name `inner` ambiguous.
- If `S` declares a functor `g`, the body can apply `p::g` and give it another name, `module h = p::g;`. Its applications have the *module-ascription* that `S` declares for it, in the body and outside. In an application `f(a)`, `p::g` is `a::g`: the types that it makes are those of `a::g` with the same arguments. `h` is a functor of the result, whose applications have those types too.
- What a declared functor makes can declare a functor in turn, at any depth. Each rule for `p::g` holds for it as well: after `module m = p::g(q);`, `m::h` is a functor of the module `m` and uses the functions and the variables of `m`. In an application it is the functor of that name in what `a::g` makes. A module or an argument matches such a declaration only if what its `g` makes has a functor that matches the declared one.
- A functor must not be applied in its own body, directly or through the bodies of other functors, also if those are in other files and nothing applies them. The body of a functor declared in it is a part of its body. A functor that is in an argument counts as applied there, if the module type of the parameter declares it.
- Two modules have the same types if they are made in the same way: by the same functor, applied to the same arguments (section 2). Names and places do not count: after `module d = f(a); module e = f(a);`, `g(d)` and `g(e)` make the same types, also if one of the applications is in another file or in the body of a functor. Two arguments are the same by the same rule. An alias is the module that it names.
- What no application makes is the same argument only if it is the same module: a file, a header, `module m { ... }` and `module m : S = a;`, each by where it is written. If that is the body of a functor, or a module that an application makes, the application is a part of it: `f(a)::m` is one argument for every `f(a)`.
- A functor may have a *module-ascription*, which is the module type of every application. The functor's parameters are in scope in it: `module sorted_set(elem : Ord) : SetOf<Key = elem::Key> { ... }`. The body is checked against it, whether or not the functor is applied. As the body declares nothing `extern`, neither can the *module-ascription*.
- In a module type, and so in a `.clmi`, a functor is declared without its body and must have a *module-ascription*: `module sorted_set(elem : Ord) : SetOf<Key = elem::Key>;`. The module defines it, and the definition must match the declaration (see Ascription). The definition may leave the ascription out: then its body inherits what the declared module type defines in full, and defines the rest. What is inherited must use of a parameter only what the definition's own parameter declares. A type that the declared parameter defines as another type, as in `type Key = int;`, is that other type in what is inherited, and the definition's parameter need not declare it. A struct, union, enum or enum union that the declared parameter defines is the type that the definition's parameter has for it, which can be abstract there. A definition with an ascription inherits from that instead, and it need not be the declared one.
- The definition can also be another functor, `module sorted_set = coll::sorted;`. It must match the declaration as one with a body must, and must not lead back to the functor that it defines. In the `.clm`, `sorted_set` is then `coll::sorted`: an application of it shows what one of `coll::sorted` shows, and has the same types.
- An application of such a functor in the `.clm` that defines it shows what the definition shows: its ascription or, without one, everything in the body and what the body inherits. An application in any other file shows the declared module type. The types are the same ones: if the `.clm` includes a file with an application to the same arguments, also in the body of a functor, a type that is abstract in that file is what the definition says it is. The names in the module are still those of the declared module type.
- If `S` declares a functor `f`, `m::f` after `module m : S = a;` is a functor of its own, and not `a::f`: its applications have the declared module type, and types that are different from those of `a::f`. An alias of `f` in `S`, `module g = f;`, is that functor, and `a::g` must then be `a::f`.
- The body of a functor must be available wherever it is applied, as source or in a compiled form.

### Name resolution

- An entity in a module is named by a path, `m::n::name`. `.` is never used for this.
- A name is private to its module when the module's interface leaves it out.
- Declarations at module level can be used before they appear (section 3). In a block, a name is in scope from its declaration to the end of the block, as in C23.
- A name is looked up in the innermost scope first: the block, then the function with its parameters and type parameters, then the module, then each module around it, then the prelude. A nested module sees the names of the modules around it, as in OCaml. A function in a module also sees what is declared below it there, as in a file, and that hides a name of a module around it. OCaml takes the one around it.
- The prelude is a module whose names are in scope everywhere, as OCaml's `Stdlib` is.
- A type may refer to itself only through a pointer, slice or function pointer, as in C23. A constant whose value depends on itself is an error.
- The prelude contains only the predeclared types (section 2).

### `using`

```
using-declaration:
    attribute-specifier-sequence(opt) using module-path :: identifier ;
    attribute-specifier-sequence(opt) using module-path :: { identifier-list } ;
    attribute-specifier-sequence(opt) using module module-path ;
```

- A *using-declaration* appears at module level only. In a block it is an error.
- The first form brings the name into the scope of the module that the declaration is in, the second each name of the list, and the third every name of the module. The name denotes what the path denotes.
- A name is brought in as everything it names in the module: an entity, a module and a module type. It must name at least one of them. A tag (section 9) is not brought in, and naming one is an error.
- The names are in scope in the whole module, before the declaration too, except in the path of an alias or of another *using-declaration*. The path of a *using-declaration* sees only what is above it, as the path of an alias does.
- The names are not members of the module, so `m::name` does not find them. Those of a `.clmi` are not in scope in the `.clm`.
- A name brought in by the first two forms is declared in the module: declaring it there again, or bringing in another entity with that name in the same way, is an error.
- A name brought in by `using module` is hidden by one that is declared in the module or brought in by the first two forms. It hides the names of the scopes around the module.
- If two *using-declarations* with `module` bring in different entities with one name, using that name is an error unless something hides both.
- Two typedef names of C headers (section 9) that denote the same type are the same entity here, as C23 6.7p3 allows a typedef name to be declared again with the same type.
- Bringing in the same entity more than once is not an error.

### Separate compilation

A module is compiled using only the interfaces of the modules it includes. This decides whether a program is valid, with three exceptions. A module that a `.clmi` declares as `module m : S;` must not be defined as itself through other such modules, and neither must a type in it. A type that a `.clmi` declares abstract must not be defined as itself through others that are abstract, as `type A = b::B*;` in `a.clm` and `type B = a::A*;` in `b.clm`: C has no such type. And a functor must not be applied in its own body, or be defined as itself, through functors in other modules. The bodies of generic functions and functors, and the definition of a module that is declared as `module m : S;`, must also be available where they are used.

## 7. Generics

C23 has no generics. `_Generic` is a separate matter (see the list at the end).

### Type parameters

A function definition, function declaration or type definition may have *type-parameters* after its name (section 3): `void swap<T>(T* a, T* b)`, `type Vec<T> = struct { T[] items; size_t len; };`.

- Inside the definition a type parameter `T` is a type that has a size and is otherwise opaque. A value of type `T` can be declared, initialised from another `T`, assigned, passed and returned. `T` can be used to form other types, such as `T*`, `T*?`, `T[]` and `Vec<T>`, and can be the operand of `sizeof`.
- Nothing else applies to a value of type `T`: no arithmetic, no comparison, no member access and no method call.
- The definition is checked once, where it is written. No error can arise from the body at a use.
- A function that needs an operation on `T` takes it as a parameter, or is written in a functor (section 6).

### Type arguments

```
type-name:
    path
    path < type-list >

generic-function-name:
    path :: < type-list >
```

- Where a type is expected, type arguments follow the name directly: `Vec<int>`. `<` opens a type argument list only there and after `::`.
- In an expression they follow `::`: `alloc::<int>(a)`.
- A `>>` token closes two open type argument lists (section 1).
- A type argument may be any type that has a size. An abstract type has none outside its module (section 6), so with `Stack` abstract `Vec<Stack>` is an error and `Vec<Stack*>` is not.

### Inference

- The type arguments of a call may be left out. They are found by matching the type of each argument against the type of its parameter, and by matching the function's return type against the type required where the call appears: `int* p = alloc(a);`.
- They are written explicitly only when neither determines them. If they are neither written nor determined, it is an error.
- Type arguments are written for all of the type parameters or for none. In a written list, `auto` in place of a type means that argument is inferred: `map::<int, auto>(&v, widen)`.
- Matching is exact. An argument whose type mentions a type parameter must have exactly the parameter's type once the type arguments are filled in; no coercion is applied to it. `fill(arr, 0)` with `int[4] arr` and a parameter `T[]` is an error, and is written `fill(arr[..], 0)` or `fill::<int>(arr, 0)`.
- **Unspecified**: whether a literal determines a type parameter. A literal has C's type (section 4), so by the rule above `v.push(1)` with `Vec<uint8_t> v` would be an error, as `1` is an `int`.
- With type arguments written in full, arguments are passed as to any other function, coercions included.

### Instantiation

- Each distinct list of type arguments gives a separate instance, compiled separately.
- `Vec<int>` is the same type wherever it is written (section 2).
- A `.clmi` declares a generic function by its header alone. Its body must be available wherever the function is used, as source or in a compiled form (section 6).
- A generic function has no C symbol and cannot be exported (section 9).

## 8. Macros

This section replaces C23 6.10 (preprocessing directives). There is no preprocessor. A macro invocation is part of the grammar and is expanded by the compiler.

### Removed

- Every preprocessing directive. `#define`, `#undef`, `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif`, `#pragma` and C23's form of `#line` are errors that name the replacement.
- The predefined macro names (6.10.10), such as `__FILE__` and `__LINE__`.

### Invocation

```
macro-invocation:
    macro-name
    macro-name string-literal
    macro-name ( macro-argument-list(opt) )

macro-argument-list:
    macro-argument
    macro-argument-list , macro-argument

macro-argument:
    expression
    type
```

- A *string-literal* or a `(` that directly follows a *macro-name* is always its argument or the start of its argument list. Which form is used does not depend on which macro is named.
- The form with a *string-literal* passes that one argument. More than one argument needs the parenthesised form.
- Arguments are parsed with the ordinary grammar and checked against what the macro accepts. A macro cannot add syntax.
- An invocation may appear wherever the kind of syntax it expands to may appear: an expression, a statement, a declaration or a *module-expression*. Line breaks have no meaning.
- The expansion is a complete piece of syntax of that kind. It is not text and is not scanned again.
- Only the built-in macros exist.

### Built-in macros

| Macro | Expands to |
|---|---|
| `#include "name"`, `#include "<name>"` | A *module-expression*: the native module in that file (section 6) |
| `#include "h.h"`, `#include("<a.h>", "b.h")` | A *module-expression*: a module of the declarations of one or more C headers (section 9) |
| `#embed "path"` | An expression of type `const unsigned char[]`: the contents of the file |
| `#error "msg"` | Nothing. It is an error if the compiler reaches it. |
| `#warning "msg"` | Nothing. The compiler reports the message if it reaches it. |
| `#file` | A string literal: the name of the current source file |
| `#line` | An integer literal: the current line number |
| `#func` | A string literal: the name of the enclosing function |
| `#to_enum(T, x)` | An expression of the enum type `T`: the integer `x` converted to `T` (section 4) |
| `#bitcast(T, x)` | An expression of type `T` with the same bits as `x` |

- The compiler reaches an invocation unless it is in an arm of a *module-switch* that is not selected (section 10).
- The file named by `#embed` is looked up as a `#include` name is (section 6). The parameters of C23's `#embed` are not available.
- `#bitcast(T, x)` requires `T` and the type of `x` to have the same size, or it is an error. Neither may be a pointer, slice or function pointer type.

## 9. C interoperation

Native code has C's representation of arithmetic types, pointers, structs, unions and enums, and C's calling convention. This section gives what is added to reach C code and to be reached from it.

### Importing headers

`#include` with one or more names that have an extension is a *module-expression* that denotes a module of C declarations (section 8).

- The headers are preprocessed and parsed as C23, together and in the order given, as one translation unit.
- Include paths and macro definitions come from the build configuration and are the same for every import in a program.
- A header in angle brackets is looked up in the `-I` directories of section 6, and then in the directories of the C compiler, as in C. A header in quotes is looked up beside the including file first, as in C.
- The module contains every declaration the translation unit contains, including those from headers that the named headers include.
- All imports share one set of C entities. A tag is identified by its name, a function or object by its name, and a type with no tag by the place of its declaration. `stdio::size_t` and `stdlib::size_t` are the same type.
- A file knows only what the headers that it reaches declare: those that it imports, and those that the modules it includes reach. A struct or union that they only declare is incomplete there, also if a header that another import reads defines it.
- Each import has its own typedef names. Two that denote the same type are the same entity where *using-declarations* bring them in (section 6).
- If two imports give one tag definitions that are not compatible under C23 6.2.7, it is an error. So it is if they give one function or object types that are not compatible.

### Imported declarations

| C declaration | Imported as |
|---|---|
| a typedef name | a type name |
| an enum type | an integer type: `int` if it has the size of an `int` and `int` has the value of every enumerator, and the enum's underlying type if not |
| an enumerator | a `constexpr` constant of the integer type that it has in C, which can differ from the one its enum is imported as |
| `_Float32`, `_Float64x` and the like of glibc | the type of Clam with the same values: `float` for `_Float32`, as in clang |
| a pointer type `T*` | `T*?`, or `T*` if the header marks it non-null: with `_Nonnull`, or for a parameter also with the attribute `nonnull` of it or of its function, or with a length after `static`, as in `int a[static 2]`, and for a result also with the attribute `returns_nonnull` |
| a function pointer type | an optional function pointer, on the same rule |
| a parameter declared as an array, `int a[]` | the pointer type it is adjusted to |
| any other array type `T[N]` | `T[N]` |
| a parameter list `(void)` | `()` |
| a return type `void` | `void` |

- A struct or union that its header packs, with `#pragma pack` or an attribute, keeps its layout. `&` and a slice of a member that may not be aligned for its type are errors. The member can be read, assigned to and copied.
- A typedef that gives its type another alignment, as `typedef struct desc desc_t __attribute__((aligned(16)));`, gives a place that alignment, as `const` does. `&` of the place is a pointer to something with that alignment. A value, a parameter and a result have none. An element has the alignment of its array or slice if the size of the element is a multiple of it. A member has the one that it is declared with, or that of the struct if that is less than the member's own.
- A pointer or a slice converts to one that asks for the same alignment or for less, and to `void*`. To more, and any difference behind a second pointer or in the elements of a slice in a function type, is an error. An explicit cast can change it. An abstract type of a functor can be given such a type only if its size is a multiple of its alignment.
- A function or variable that the header itself defines, as `static` or `inline`, is imported as any other. As in C, one that is `static` can differ for each list of headers, and each module has its own.
- A `static` variable of a header, or a `static` function that is not `inline`, can be used only in the file that includes the header. It is an error to use one through another module, as `lib::h::counter` where `lib` includes the header, also by an alias, a `using`, a module with a module type, a macro, or a `static` pointer to it. A variable that is `const` all through can be used everywhere. See "Functors" for the code of a functor, which can use neither.
- The headers of all the functions, variables, macros and structs that a module uses are included in one translation unit, in the order of their imports, and after them those that only another module imports. It is an error if they cannot be, or if one of these names would then mean something else than after the headers of its own import: a function whose type has a struct with other members, a `static` function with another body, or a name that another header defines as a macro. A struct counts if its size or a member is used, also when it comes from the interface of another module, and one that has no tag also if only a pointer to it is used.
- A parameter or a result of a function is a `T*` if one of the declarations that the file reaches marks it. A parameter has a `restrict` only if all of them have it. So with glibc `memcpy` is a `void*?(void* restrict, const void* restrict, size_t)`, and a `T*?` for one of its parameters is an error: ``mismatched types``, with the note ``the C header says that this argument must not be null``.
- The attribute `nonnull` of a function is also about the arguments for its `...`, which have no type to say so. A `nullptr` that is written there gets a warning, and any other null gets none.
- An imported function is called directly, with C's calling convention. A function declared with `...` may be called with variable arguments. Such an argument cannot have size 0. If a type in the body of a functor has size 0 only for the argument of an application, the error is at the application.
- **Unspecified**: how a declaration is imported when it uses a C23 feature that is not in the first version: a flexible array member, a variable-length array, `_Atomic` or `_BitInt`.

### Tags

```
tag-name:
    module-path :: identifier
```

- `struct m::name`, `union m::name` and `enum m::name`, with no body, name the type with that tag in the imported module `m`. The keyword comes before the path: `struct libc::stat`. The path is required; `struct stat` is an error.
- A name without the keyword never refers to a tag. `struct libc::tm` is the only way to write that type, even if nothing else is called `tm`.
- `typeof(libc::stat)` refers to the function `stat`, and `sizeof(struct libc::stat)` to the struct.

### Macros in headers

Declarations in a header are imported after macro expansion. A macro definition is imported by parsing its replacement list as a C expression:

- If it is an object-like macro whose replacement is a constant expression, it is imported as a `constexpr` constant: `EOF`, `O_RDONLY`.
- A string literal is a constant of the type of `c"..."`, `const char*`. A null pointer constant such as `NULL` is `nullptr`.
- If it is an object-like macro whose replacement is another expression, its name stands for that expression, evaluated at each use. It can be assigned to if the expression is an lvalue: `stdout`, `errno`.
- A function-like macro, and a macro whose replacement is not an expression, is not imported.

### Names that a header forbids

- A use of a name that a header declares with `__attribute__((unavailable))`, or of a function with `__attribute__((error("...")))`, is an error, whether the function is called or not.
- A struct with an `unavailable` member has no known size in Clam.
- A call of a function with `__attribute__((warning("...")))` is a warning.

### `[[export]]`

`[[export("name")]]` on a function definition gives the function the C symbol `name` and C's calling convention, so that C code can call it.

- Every other native function and variable has a symbol chosen by the implementation, which C code cannot rely on.
- A generic function and a functor cannot be exported. A function that uses one instance of them can.
- Each type in the declaration of an exported function must have a specified layout.
- An exported function cannot take or return an array by value, or a value of size 0. The result can be `void`. Neither can a function declared with `extern`, nor any function type in the type of what is declared with `extern`, behind a pointer or in a member: C passes a pointer there, so `int[3]*` is what to write. A value has size 0 if it has nothing in it that takes space, as one of `struct {}` or `struct { struct {} a; }`.
- Neither can they take or return a type by value that is incomplete where the declaration is, such as an abstract type of another module (section 6). In a `.clmi`, an abstract type of the module itself can be used so, also one of a module that the `.clmi` declares as `module m : S;`: the definition of the type in the `.clm` must then be one that C can pass. In a module type any abstract type can. The function types in the type of what is declared with `extern` follow the same rule, also those in the members of a struct that another module declares: `extern void keep(lib::Handle* handle);` is an error if `lib::Handle` has a member `void(Hidden)* use` and `lib` declares `Hidden` abstract.
- **Unspecified**: whether a variable may be exported.

### `main`

A function named `main` at the top level of the program's root module is the entry point. It has the C symbol `main` without `[[export]]`, and the type `int()` or `int(char*[] args)`. `args` has the `argc` elements of C's `argv`, starting with the program's name, without the null pointer after them. C's `int main(int argc, char* argv[])` is an error that names the second form. The root module is the file given to the compiler to build, which for a package is `src/main.clm`.

## 10. Conditional compilation

This section replaces C23's conditional inclusion (6.10.2).

### The `target` module

`target` is a built-in module of `constexpr` constants that describe the target and the build flags. It is available in every module without an include, and is resolved before anything else. `DESIGN.md` uses `target::os`, `target::OS_LINUX` and `target::OS_WINDOWS`. **Unspecified**: the full contents of `target`.

### Module selection

```
module-switch:
    switch ( constant-expression ) { module-case-list }

module-case-list:
    module-case
    module-case-list module-case

module-case:
    case constant-expression : module-expression ;
    default : module-expression ;
```

A *module-switch* is a *module-expression* (section 6): `module os : OS = switch (target::os) { ... };`.

- The controlling expression and the `case` expressions are evaluated at compile time. The `module-expression` of the matching case, or of `default` if none matches, is the module denoted. If none matches and there is no `default`, it is an error.
- Only the selected *module-expression* is resolved and type checked. The others may refer to things that do not exist for this target, and a `#error` in one of them has no effect.
- If the binding has a *module-ascription*, the selected module is checked against it, so users cannot depend on anything specific to one target.
- **Unspecified**: whether the controlling expression may refer to constants other than members of `target`.

### What is not conditional

A `switch` statement in a function is an ordinary statement even when its operand is a constant: every case is type checked for every target. There is no compile-time branch below the level of a module. Code specific to a target goes in a selected module.

## Unspecified

Lexical:

- Whether `c` combines with `u8`, `u`, `U` or `L`, and concatenation of string literals with different prefixes.

Types:

- A way to give every element of an array, or a range of them, a value other than zero.
- How a variable is left uninitialized on purpose, as with Zig's `undefined`.
- Whether `xs.ptr` and `xs.len` of a slice can be assigned to, or have their address taken.
- Taking a slice of an array that is not an lvalue.

Modules:

- Which application a method call uses, when the type of the value is from a functor.

Generics:

- Whether inference should look through coercions (exact matching is the starting rule).
- Whether a literal determines a type parameter.

Constant expressions:

- A `constexpr` function in a module type other than that of a `.clmi`.

C interoperation:

- Importing declarations that use flexible array members, variable-length arrays, `_Atomic` or `_BitInt`.
- Whether a variable may be exported.

Conditional compilation:

- The contents of `target`.
- Whether a module switch may depend on constants other than `target`.

C23 features not in the first version, to be decided later (bit-fields, `volatile`, `restrict` and `alignas` are kept as in C23):

- Variadic function definitions (`...`, `va_list`).
- Flexible array members and variable-length arrays.
- `_Atomic`, `_Generic`, `_BitInt`.

Open questions carried from `DESIGN.md`:

- Error handling, except that it uses a result type and `try`.
- Whether part of a program can choose its own build mode.
