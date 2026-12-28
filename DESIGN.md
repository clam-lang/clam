# Clam design draft

Status: first draft, 2026-12-24. The name is an anagram of Caml that starts with C. The commands are `clam`, `clamc` and `clam-lsp`, and the files are `.clm` and `.clmi`. Syntax in the examples is provisional; the decisions are in the prose.

## Goals

- An evolution of C23: same expressions, statements, types, layout and calling convention.
- Code that compiles as both C and Clam must behave the same in both. Clam may be stricter and reject what C allows, but must not give it another meaning.
- ABI compatible with C. Calling C is direct; being called from C is explicit. Not a source superset.
- An OCaml-style module system: structures, signatures, functors.
- Fix the well-known problems: null, untagged unions, NUL-terminated strings, cleanup, error handling.
- Borrow from Zig and C3 where they have already solved something.
- Where this document is silent, the default is C23 for the core language and OCaml for the module system.
- Separate, modular compilation: a module is compiled on its own, against the interfaces of the modules it includes.

## Non-goals

- No preprocessor and no textual inclusion.
- No Zig-style comptime where types are values. Generics come from type parameters and functors.
- No user-defined macros or reflection in the first version (see Deferred).

## C compatibility

- C here is the C of clang and GCC, with their extensions, such as an empty struct of size 0. MSVC is not supported, and never will be: it is no reason to avoid anything.
- C headers are imported directly by the compiler, with `#include`. No bindings step.
- Nothing is visible to C unless it is exported. A function is exported by giving it a C name, and is then an ordinary C function with that symbol:

```c
[[export("mylib_connect")]]
int connect(Addr* addr) { ... }
```

- Every other symbol is mangled. The scheme is an implementation detail and not meant to be used from C.
- Exposing a library to C means writing exported wrapper functions, as in Rust. Generic functions and functors cannot be exported; a wrapper that uses a concrete instance can.
- A type can appear in an exported declaration only if its layout is specified. Layouts that are not specified yet, such as those of abstract types, are not ABI safe.

### Importing C headers

For C headers, `#include` takes one or more headers and produces a module. With several, they are preprocessed together in the order given, as one translation unit.

```c
module stdio = #include "<stdio.h>";
module mylib = #include "mylib.h";
module x11 = #include("<X11/Xlib.h>", "<X11/Xutil.h>");

stdio::printf("hello\n");
struct stdio::tm* t;
```

- A header is named by a string literal, because a macro argument is ordinary syntax. Angle brackets go inside the string: `"<stdio.h>"` means what `<stdio.h>` means in C, and `"mylib.h"` what `"mylib.h"` means. Include paths and macro definitions such as `_GNU_SOURCE` come from the build configuration and are the same for every import in a program.
- The headers are preprocessed and parsed by a real C front end. The module contains everything the preprocessor saw, including what the headers themselves include.
- All imports share one C world. A tag is identified by its name, a function or variable by its name, and an untagged type by where it is declared. `stdio::size_t` and `stdlib::size_t` are the same type. This differs from Zig, where each `@cImport` produces its own unrelated copies, so a value from one import cannot be passed to a function from another.
- If two imports see the same tag with definitions that are not compatible under C's rules, it is an error. This can happen when a header's contents depend on what was included before it. In C the same situation is undefined behaviour.
- The C that a module becomes includes the headers of what it uses, so a macro, or a function that a header defines, needs nothing in between. As in C, each module has its own copy of what a header defines as `static`, a variable too. If a module uses things from two imports that cannot be included in one C file, or that change what the other means, it is an error. One of them can be moved into a module of its own.
- Declarations in the header are already macro-expanded by the time they are imported. Macro definitions are different: they are not declarations, so each one is imported by parsing its body as a C expression.
  - If the body is a constant expression, the macro becomes a `constexpr` constant: `EOF`, `O_RDONLY`.
  - If it is some other expression, the name stands for that expression, evaluated at each use: `stdout`, and `errno`, which can also be assigned to.
  - Macros with parameters, and macros whose body is not an expression, are not imported. A C function can wrap one that always takes the same types, as `WIFEXITED(status)` does. One that takes any type, as `MAX(a, b)` does, or a type or a member, as `offsetof` does, cannot be used for now.
- A C name spelled like a keyword is written in backticks, as in Swift: ``ev.`type` ``. Any name can be written this way.

## Errors and warnings

- An error is for code that is wrong: it breaks a rule of the language, has no meaning, or would mean something else in C.
- Code that is legitimate but pointless is accepted with a warning. Its meaning is clear, and only a part of it has no effect: `p ?? q`, `p!` and `p == nullptr` where `p` is never null.
- Code that is valid, but is often a mistake, is also a warning: a `case` that falls through with no mark, or `if (f) defer fclose(f);`.
- Finding out more about a value never makes valid code an error. After `if (!p) return;`, `p ?? q` is still accepted.
- Some code is checked more than once, as a deferred statement is at each exit. An error at any one of them is an error. A warning is given only if it holds at all of them, as what is pointless at one can be needed at another.
- Clam does not write again the analyses that C compilers have. `clamc` has libclang read the C that it generated, and shows what that finds about the program at the place in the module: a `printf` whose arguments do not fit its format, `x == x`, `x = x`, a comparison with a string literal, or a function that always calls itself. It is the same whichever C compiler then builds the program. It is always a warning, so whether a program is valid does not depend on clang.
- Such a warning about a deferred statement is given once, also if it is only at some of the exits, which cannot be told from what clang says. None of them depends on what is known at an exit.

## Parsing

The grammar is context free: the parser never needs to know whether a name is a type.

- A statement is a declaration when it begins with a type, then a name, then `=`, `;` or `,`. Otherwise it is an expression. `T * x;` always declares `x`. Only the beginning decides, so a statement is never read twice, and what it is can be told from its first few tokens. C# has the same kind of rule. The first clause of a `for` and the parentheses of `if`, `switch` and `while` are decided the same way, with the same three tokens after the name. `a ? b = c : d;` begins like a declaration of `b` and is an error. Nothing is lost, as an assignment cannot be inside a conditional expression.
- Assignment is a statement, not an expression. `x = y;`, `x += 1;` and the other compound assignments are statements, and one can also be the first or the last clause of a `for`. An assignment inside an expression is an error: `if (x = y)`, `a = b = c`, `f(x = 1)`, `while ((c = next()) != end)`. So `=` in a condition is never a mistyped `==`, and an expression changes a variable only through `++`, `--` or a call. C's `while ((c = next()) != end)` is written with a declaration: `while (int c = next(); c != end)`.
- There is no `&&=`, `||=` or `??=`, as in C and C++. Each would skip its right side at times, which no other assignment does: `ok &&= check(x);` would not call `check` once `ok` is false. Write `ok = ok && check(x);`.
- `++` and `--` stay expressions, as in C23. `xs[i++]`, `*p++` and `for (...; i++)` are idiomatic C, and making assignment a statement is not a reason to remove them.
- A function is not declared in a block. Module-level names can be used before they are declared, so there is nothing to declare ahead, and it keeps `(` out of the rule above: `a * b(c);` is always an expression.
- There are no declarators. A declaration is a type written whole, then a name: `int* p`, `char[4096] buf`, `bool(int)* pred`. The `*` belongs to the type, not the name.
- One declaration can declare several variables, and all of them have the written type: `int* a, b;` is two `int*`, unlike C.
- A declared name is never in parentheses. `T (x);` is always a call.
- A cast is C's, `(T)x`. The parser does not know whether `T` is a type, so it goes by what is around the name, as C# does. `(int)x` and `(T*)x` can only be casts, and so can a name in parentheses with only an operand after it, as in `(T)x` and `(T)1`. `(T)(x)` has the tree of a call, and is a cast if `T` turns out to be a type. `(T)-x`, `(T)+x`, `(T)*x` and `(T)&x` are always binary operators. If `T` is a type that is an error, and the cast is written `(T)(-x)`. So is `(T)(x).y`, where C casts `(x).y`. Accepting these as C does would mean applying precedence after names are resolved, which is not worth it for a pair of parentheses. An earlier draft had a macro, `#cast(T, x)`, instead.
- Type suffixes stay postfix, `T*`, `T*?`, `T[]`. Prefix forms (`*T`, `?*T`, `[]T`) would be easier to parse, but declarations would no longer read as C, and with `type name` order that matters more.
- The operand of `sizeof` is parsed as type-or-expression and resolved during name resolution.
- `<` opens a type argument list only where a type is expected, or after `::`. In `Vec<Vec<int>>` the `>>` closes two lists.

## Modules

A structure groups types, functions and constants. A signature describes what a structure exposes. This is the `.h`/`.c` split made into a checked language feature.

```c
module type IntStack {
    type Stack;
    Stack* new();
    void push(Stack* s, int x);
    bool pop(Stack* s, int* out);
}

module array_stack : IntStack {
    type Stack = struct { int[] items; size_t len; };
    ...
}
```

- Ascribing a signature hides everything not in it.
- A struct body in a module type gives each module ascribed to it its own type, as in OCaml. Unlike OCaml the module does not write the body again.
- So after `module s : Shape = shape;`, where `Shape` gives `Point` a struct body, `s::Point` and `shape::Point` are different types, as in OCaml. To keep them the same, `Shape` leaves `Point` abstract and the ascription says what it is: `module s : Shape<Point = shape::Point> = shape;`. Making them the same type by itself was considered. It would need an exception for a body that mentions a type that `Shape` makes abstract, as one type would have two definitions.
- Matching a module against a signature, and scoping, follow OCaml: order does not matter, extra declarations are hidden, and a nested module sees the names of the modules around it.
- A signature can give a type with its definition, `type Point = struct { int x; int y; };`, so that users see its members, as in an OCaml `.mli`.
- What a signature defines in full is supplied only to a module whose body is written with the ascription. A module that already exists, as in `module m : S = a;` or the argument of a functor, must have the same definitions itself, as in OCaml.
- A type left abstract in a signature is an incomplete type outside the module, as `struct Stack;` is in C: it can be used only behind a pointer. Its size is not in the interface, so a module compiles against the `.clmi` alone, and changing a private representation does not recompile the modules that use it. A type that users hold by value is given with its definition.
- The exception is an abstract type of a functor parameter, such as `Key` in `sorted_set(elem : Ord)` below. It is complete inside the functor, because the functor is compiled for each application, where the type is known. The argument must supply a complete type for it, which is checked at the application.
- The argument's type for it must also have nothing `const` in it by value, for now: `type Key = struct { const int id; };` is rejected at the application. The body can assign to a `Key`, and is checked without knowing what it is. What a pointer in it points to can be `const`.

### Naming

By convention, modules are lower case, including functors and their parameters. Types and module types are capitalised. Functions and variables are lower case. Built-in types and names imported from C keep their own spelling.

### Functors

A functor is a module parameterised by modules. It is monomorphised at each application.

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted_set(elem : Ord) {
    type Set = struct { elem::Key[] items; };
    void insert(Set* set, elem::Key x) { ... elem::compare(x, set.items[i]) ... }
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { ... }
}

module int_set = sorted_set(int_ord);

int_set::Set s;
int_set::insert(&s, 5);
```

- There is no separate system of bounds. The parameter's signature is the bound: the functor body may use exactly what the signature declares, and is checked against it at the definition, not at instantiation.
- No compile-time constant depends on a functor's parameter, for now. `sizeof(elem::Key)` is an ordinary value in the body, and cannot be in the length of an array, the value of an enumerator, a `case` or a `static_assert`. A signature cannot ask for a constant without giving its value, so a container with an inline array of `cfg::SIZE` elements cannot be written. With such constants, either two types would be compared by the expressions in them, or an error could appear only at an application. Allowing a constant of the parameter by its name alone, as Rust's const generics do, can be added later and breaks no program.
- A functor can have a signature on its result, with the parameters in scope: `module sorted_set(elem : Ord) : SetOf<Key = elem::Key> { ... }`. This is how a functor hides its representation.
- `SetOf<Key = elem::Key>` is `SetOf` with its abstract type `Key` made equal to `elem::Key`. It does the job of OCaml's `with type`, in the syntax of Rust's `Iterator<Item = u32>`.
- A module type can be written by name, refined as above, or in place as `{ ... }`, which is OCaml's `sig ... end`.
- In a `.clmi` a functor is declared by its header and its module type, with no body: `module sorted_set(elem : Ord) : SetOf<Key = elem::Key>;`. The definition in the `.clm` need not repeat the module type.
- In a module type, `module m : S;` declares a module by its module type alone, as OCaml's `module M : S` does. A `.clmi` can so give users an ascribed module or an application without saying what it is made from.
- A function or variable of C's satisfies a declaration without `extern`, as OCaml's `external` satisfies a `val`: `int compare(Key a, Key b);` in a module type can be met by a C function. A declaration with `extern` needs one of C's. Only a `.clmi` and its own `.clm` must agree on `extern`, as modules that see the `.clmi` link against the name it gives.
- A functor is for a parameter that comes with operations. Code that is generic over a bare type uses a type parameter instead (see Generics).
- A functor cannot be applied in its own body, directly or through another functor, as in OCaml. It has to be said because the order of declarations does not matter, so the name is in scope there. It also means that there are finitely many applications to compile.
- An application bound to a name is a concrete module. For now an application must be bound, and its arguments are module names; `sorted_set(int_ord)::Set` and `f(g(x))` are not accepted. Whether to relax this will be decided during implementation.
- A module or module type can be given another name: `module tcp = net::tcp;`, `module type Stack = IntStack;`. Like `type`, this is only an alias.
- A file is always a plain module, never a functor. A functor is declared inside one, as OCaml's `Set.Make` is: `coll::sorted_map(word_ord)`.

### Methods

`x.f(a)` is sugar for `m::f(x, a)`, where `m` is the module that defines the type of `x`. There is no other dispatch and no separate method namespace.

If the function takes a pointer and `x` is a value, its address is taken automatically, as in Go: `s.push(1)` is `array_stack::push(&s, 1)`. `x` must be addressable.

If `x` is already a pointer it is passed as it is, and extra pointer levels are dereferenced. The module is the one where the type's body is written, whatever name the type is used under, so an alias in another module adds no methods. Built-in arithmetic types have no methods.

A member is found first: if `x` has a member `f`, `x.f(a)` calls the member, as in C, and the module function is written `m::f(x, a)`.

Unlike Go, a pointer is never dereferenced into a by-value parameter, because that copies the value silently: with `Vec* x` and `len(Vec v)`, `x.len()` is an error and is written `(*x).len()`.

### Files and includes

A file `tcp.clm` is a module. Its contents are the module body, with no `module` wrapper. `tcp.clmi`, if present, is its signature: its contents are implicitly a module type, as with OCaml's `.mli`. Without one, the whole file is the interface.

Unlike an `.mli`, the interface is part of the module, so nothing is defined twice. A type defined in `tcp.clmi` is in scope in `tcp.clm` and is not repeated there. `tcp.clm` supplies what the interface leaves open: the definition of each abstract type and the body of each function, plus anything private. This gets what C gets from a `.c` including its own `.h`, but checked. The interface must stand alone: it cannot use names that only `tcp.clm` declares.

An interface can also hold constants (`constexpr int MAX_CONN = 64;`), variables (`int verbosity;`, defined in the `.clm`) and module bindings (`module tcp = #include "net/tcp";`, which is how a module with an interface exposes `net::tcp`). The rule is the same throughout: what the interface defines in full is not repeated, and what it only declares is completed in the `.clm`.

A module in another file is brought in with `#include`, named without an extension:

```c
module tcp = #include "tcp";
module io  = #include "<std/io>";

tcp::connect(addr);
```

- The name resolves to `tcp.clmi` if it exists, otherwise `tcp.clm`. Writing either extension is an error. A name with an extension, such as `"<stdio.h>"`, is a C header.
- The search is C's: a plain name is looked up relative to the including file, and may start with `./`; a name in angle brackets, `"<std/io>"`, through the paths in the build configuration.
- A module is identified by its resolved file. Including it from several places gives the same module, with the same types, and it is compiled once.
- There is no global module tree and no other way to refer to a module in another file. Directories do not nest by themselves: `net.clm` containing `module tcp = #include "net/tcp";` is what makes `net::tcp` exist.
- Module paths are written with `::`. `.` is only for members and method calls, so a local variable never hides a module. Module names are lower case.
- Modules and module types each have their own name space, as in OCaml, so a module `string` and a variable `string` can coexist. Types still share a name space with functions and variables. There is no real choice: C does the same for typedef names, so imported headers rely on it, and it is what makes `sizeof(x)`, `typeof(x)` and a macro argument unambiguous when the operand can be either a type or an expression.
- Includes cannot form a cycle.
- A functor's body must be available wherever it is applied, so a library that exports a functor ships its source or a compiled form of it, not only a `.clmi`.

### `using`

`using` lets a module's names be written without their path:

```c
using std::name;       // one name
using std::{a, b};     // several
using module std;      // every name in std, as OCaml's open
```

- The syntax is C++'s and the braces are Rust's. `using` is a keyword.
- It is allowed at module level only, for now. In a function it is an error.
- Provisional: the path in a `using` or in an alias sees only the modules and `using`s above it. `using module std; module v = vec;` makes `v` a name for `std::vec`, and `module a = b; module b = a;` is an error at the first `b`. The path of a module type is read the same way, as in OCaml, so a module type cannot contain itself. So no path can lead back to itself, and these declarations are read once, from the top. A name that the module itself declares further down is an error there, and is not looked up in the `using`s above. Everything else still sees the whole module, in any order. OCaml's `open` goes in order too. In Rust the order means nothing and each `use` sees the others, which needs repeated passes and errors for cycles.
- It only gives another way to write a name: `a` and `std::a` are the same entity. `using std::vec` brings in whatever `vec` names, which can be an entity, a module and a module type at once.
- As with OCaml's `open`, the names are not members of the module that has the `using`, and one in a `.clmi` is not in effect in the `.clm`.
- Tags are not brought in. `struct libc::stat` stays the only spelling.
- Clashes follow Rust. A name in `using std::a` counts as declared there, so another `a` in the module is an error. The names of `using module` are weaker: whatever else the module declares hides them, and a name that two of them give is an error only where it is used. One entity that arrives twice is not a clash, which C headers rely on: `size_t` is in most of them. OCaml's rule, that the last `open` wins, was rejected because functions and types do not depend on the order of declarations, and because a library that adds a name could silently change what a program means.

## Generics

There are two kinds of generic code, split by whether the code needs operations on the type.

| Needs | Mechanism | Parameter lives on |
|---|---|---|
| Nothing: the type is only stored, copied and passed around | Type parameter | The function or type definition |
| Operations on the type, such as comparison | Functor with a module type | The module |

The reason for the split: a parameter belongs on the module when a group of functions must agree on it. A sorted set's `insert` and `find` have to use the same ordering, and a functor fixes it once. A bare type has nothing to disagree about, so each function can take it independently.

### Type parameters

```c
module vec {
    type Vec<T> = struct { T[] items; size_t len; };

    void push<T>(Vec<T>* v, T x) { ... }
    bool pop<T>(Vec<T>* v, T* out) { ... }
    Vec<B> map<A, B>(Vec<A>* v, B(A)* f) { ... }
}

void swap<T>(T* a, T* b) { T tmp = *a; *a = *b; *b = tmp; }

vec::Vec<int> v;
v.push(1);            // vec::push(&v, 1), with T inferred as int
swap(&x, &y);
```

- **A type parameter is opaque.** Inside the definition a `T` can be stored, copied, passed, pointed to and measured with `sizeof`. Nothing else: no arithmetic, comparison, member access or method calls.
- **Checked once.** Because the body cannot depend on what `T` is, it is type checked at the definition, and no error can appear only at some use.
- **Inferred.** Type arguments are found by matching argument types against parameter types, and from the type the result is used as: `int* p = alloc(a);`. They are written explicitly only when neither determines them.
- **Explicit type arguments follow Rust.** Where a type is expected they are written plainly, `Vec<int>`. In an expression, `<` after a name is always less-than, so type arguments need `::` first: `alloc::<int>(a)`. The list is complete or absent; `auto` stands for one to infer, `map::<int, auto>(&v, f)`, as C23's `auto` already means "infer this type".
- **Exact matching to start.** Inference does not look through coercions: an `int[4]` does not match a `T[]` parameter, so it is `fill(arr[..], 0)` or `fill::<int>(arr, 0)`. Whether a literal is an exception is open, now that `1` is always an `int`: `v.push(1)` with a `Vec<uint8_t>`. This is the simplest rule and will be loosened if it turns out to be a nuisance.
- **Operations are passed in.** A function that needs to compare or hash takes the operation as an argument, `void sort<T>(T[] xs, bool(T* a, T* b)* less);`, or is written as a functor.
- **Compiled per use.** Each distinct set of type arguments is compiled separately. `Vec<int>` is the same type wherever it is written.
- **Declared in the interface, defined in the implementation.** A `.clmi` contains only the declaration, `void swap<T>(T* a, T* b);`, never code. The compiler must be able to see the body wherever the function is used, from the source or from a compiled form of the module. The same holds for functors. Only `mono`, which makes the copies, looks at another module's implementation. Everything before it, all checking included, sees interfaces alone.

### Built-in type constructors

The operations on `T[]` and `T*` are generic functions in ordinary library modules, and the method sugar resolves to them:

```c
int[] xs = ...;
xs.reverse();         // slice::reverse(xs)
xs.fill(0);           // slice::fill(xs, 0)
```

## Types

### Type definitions

`type name = <type>;` is the only way to name a type. Native code has no tags and no `typedef`: `struct Point` does not exist, and types share one namespace with functions and variables.

```c
type Point = struct { int x; int y; };
type Color = enum { RED, GREEN, BLUE };
type Handler = void(Request* req)*;
type Meters = int;

type Node = struct { int value; Node*? next; };   // recursive, no forward declaration
```

`type` is always an alias. It names whatever type the right-hand side denotes and never creates one. This is an axiom: replacing an alias with the type it names never changes what a program means. Whether two types are the same depends on the kind of type expression:

- **Structural**: `T*`, `T*?`, `T[]`, `T[4]`, `R(A)*`. Two of these are the same type when their parts are the same. `const` is not a type of its own: it belongs to a place, or to what a pointer or a slice points to, where it is a part of that type, so `const int*` and `int*` differ.
- **Generative**: `struct { ... }`, `union { ... }`, `enum { ... }`, `enum union { ... }`. Each body written in the source is a new type, distinct from every other, whatever its members are.

```c
type A = struct { int x; };
type B = struct { int x; };   // a different type from A
type C = A;                   // the same type as A
type P = A*;                  // the same type as C*
```

- Functors are applicative: applying the same functor to the same arguments gives the same types. Precisely, a generative type's identity is the position of its body in the source, plus the module arguments of any functors enclosing it and the type arguments of the definition it belongs to.
- A body can be used without a name, `struct { int x; } p;`. Its type cannot be written anywhere else, so nothing else is assignable to it.
- A type distinct from its representation is made by sealing a module with a signature that declares the type without a definition, as `type Stack;` does above. Such a type is used behind a pointer. For one held by value, a struct with one member does the job: `type Fd = struct { int raw; };`.
- In C, a named struct corresponds to `typedef struct Point { int x; int y; } Point;`.

#### Imported C tags

Native code cannot declare tags, but C headers do, and a tag can share its name with a function: `struct stat` and `stat()`. So `struct m::name`, `union m::name` and `enum m::name`, with no body, refer to a tag in the imported module `m`.

```c
struct libc::stat st = {};
libc::stat(path, &st);
```

- A name without the keyword never refers to a tag. `struct libc::tm` is the only spelling of that type, even when nothing else is called `tm`.
- An imported typedef such as `FILE` is an ordinary type name.
- The module path is required, as for every other name from a header, and the keyword comes first: `struct libc::stat`. A bare `struct stat` is an error; it would be the one name resolved without a path.
- As in C, `typeof(libc::stat)` refers to the function, and `sizeof(struct libc::stat)` to the struct.

### Empty structs and `void`

`struct {}` is allowed. It has size 0 and one value, written `{}`.

`void` is not a special type: it is the empty struct, as if predeclared by `type void = struct {};`. It stays a keyword, so it cannot be redefined.

```c
void nothing = {};
void log(char[] msg) { ... return; }    // return; is return {};
```

- A function with no parameters is written `f()`, as in C23. `f(void)` is an error, since it would mean one parameter of type `void`.
- `void*` follows from that: it is a pointer to the empty struct, and reading through one gives `{}`. C's `void*` is the same type. Any pointer to a value converts to it, so that `free(p)` is written as in C.
- `sizeof(void)`, and `p[i]` and `p + i` of a `void*`, are errors. Clang and GCC take the size of `void` to be 1 there, so with 0 the same code would mean something else. `struct {}` has size 0 in both, and allows all of them.
- A zero-size value takes no space in a struct or union and cannot be passed to or returned from C by value.

### Struct values

A braced initializer can be used as a value wherever the type is known from context: an initializer, an assignment, a `return`, or an argument to a parameter of known type. The type also reaches into nested braces and the branches of a `?:`.

```c
return { .end = {} };
p = { .x = 1, .y = 2 };
```

Where the type is not known, it is written first, as in C: `(Point){ .x = 1, .y = 2 }`.

### Predeclared types

The sized integer types have their C names and need no include: `size_t`, `ptrdiff_t`, `intptr_t`, `uintptr_t`, `int8_t` to `uint64_t`, and the character types `char8_t`, `char16_t`, `char32_t` and `wchar_t`. They are the same types as the ones C headers declare. They are ordinary names and can be shadowed, as in Rust and Go. They come from a prelude module whose names are in scope in every module. It has nothing else in it, so that a file shows where every other name comes from.

### Pointers and null

- `T*` is never null. `T*?` may be null and must be checked before dereference.
- `T*?` has the same representation as a C pointer.
- Pointers in imported C headers are `T*?` unless the header says otherwise, e.g. `_Nonnull`.
- `nullptr` is the only null constant.

### Optionals

`?` is only for pointers and function pointers for now: `T*?` and `R(P)*?`. Optionals of other types, such as `int?` and `T[]?`, and optional access, `x?.m`, were in earlier drafts and are removed. They may return.

`T*?` has the same layout as `T*`, with null as the empty value, and the same holds for function pointers.

An optional is unwrapped by flow narrowing, so that idiomatic C works: after `if (p == nullptr) return;`, `p` is a `T*`.

- Only a local variable or parameter whose address is never taken is narrowed, until it is assigned again. Nothing else in the program can then change it. A member is copied to a variable first: `if (Node*? n = p.next)`. Narrowing `p.next` itself would have to end at every call, so that adding a call could break code further down.
- A narrowed `p` simply is a `T*`, so `auto q = p;` declares a `T*`.
- `p!` asserts that `p` is not null, as in Swift. A null is a failed check.
- `p ?? q` is `p`, or `q` when `p` is null, as in Swift and C#. It binds as in C#, just above `?:` and from right to left.
- `p ?? q`, `p!` and `p == nullptr` are accepted on a `p` that is never null, with a warning (see Errors and warnings).
- `c ? p : nullptr` is a `T*?` when `p` is a `T*`.

### Uninitialised and zero values

- A variable must be assigned before it is used, as in Rust. It may be declared first and assigned later, on every path: `int n; if (c) n = 1; else n = 2;`. It is assigned as a whole, so `Point p; p.x = 1;` is an error, and so is `&n` before `n` has a value. A module's variable must have an initializer. A way to leave one uninitialised on purpose, like Zig's `undefined`, is decided on and is to come, with its syntax still open: it is needed for large buffers, and for filling an array of structs in a loop.
- A braced initializer must give every member and element, as in Rust, so a member added to a struct is an error everywhere it is not given. The one exception is `{}`. `int[] xs = {};` is still an empty slice.
- `{}` zeroes an array, a struct or a union, as in C23, if zero is a value of everything in it: `char[4096] buf = {};` and `struct libc::stat st = {};`, whose address C can then be given to fill it in. Numbers, `bool` and optional pointers have a zero, and so does an enum with an enumerator that is 0. A `T*`, a slice and an enum union have none. Any other list that is too short is an error, as in Zig and C3. That includes C's `{ 0 }`, which would otherwise be a special form.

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
- A function's name used as a value is a pointer to it, and `&f` and `*f` are the same pointer, as in C.
- A function pointer does not convert to `void*`, as in C.
- A function type without the `*` is not a value type, as in C. It has no size and cannot be the type of a variable, parameter, member or return value. It only appears as what a function pointer points to.
- `foo(a, b) * c;` is a declaration under the declaration-wins rule.

### Slices and strings

- `T[]` is a pointer and a length, read as `xs.ptr` and `xs.len`. Indexing is bounds checked.
- Access is checked wherever the length is known: indexing a slice or an array, and taking a slice. Indexing a raw pointer is not. An index may have any integer type, as in C, and a negative one fails the check.
- A slice has the layout of the C struct `struct { T* ptr; size_t len; }`, so it is ABI safe. `xs.ptr` is a `T*` and is never null, even for an empty slice.
- A braced list where a slice is expected is a slice literal: `int[] xs = { 1, 2, 3 };`, `sum({ 1, 2, 3 })`. It makes an unnamed array with the lifetime of a C compound literal: static at module level, the enclosing block inside a function. Braces for a slice are always elements; a slice is built from a pointer and a length by a library function.
- `xs[a..b]` is the slice from index `a` up to but not including `b`. Either bound can be left out: `xs[a..]`, `xs[..b]`, `xs[..]`. An array is sliced the same way; a raw pointer cannot be. A `.` followed by another `.` does not continue a number, so `xs[1..2]` is `1`, `..`, `2`.
- An array type is written `T[N]`, with the size in the type: `char[4096] buf;`, not C's `char buf[4096];`. An array coerces to a slice.
- `T[*]` takes the length from the initializer, as in C3: `int[*] a = { 1, 2, 3 };` is an `int[3]`.
- Adjacent brackets are in C's order, outermost first: `int[3][4]` is 3 arrays of 4 `int`, and `m[2][3]` is in bounds. `[]` follows the same rule: `int[][3]` is a slice of `int[3]`.
- A string literal, `"hello"`, is a `const char[]`. It is not NUL-terminated.
- A C string literal, `c"hello"`, is a `const char*` to NUL-terminated bytes, for passing to C: `stdio::fopen(path, c"r")`. The prefix follows C's own `u8"..."` and `L"..."`, and Rust's `c"..."`.
- C's other prefixes, `u8`, `u`, `U` and `L`, are kept. Each is a slice with no terminator, like the plain literal: `const char8_t[]`, `const char16_t[]`, `const char32_t[]` and `const wchar_t[]`. Whether `c` combines with them is not decided.
- Arrays, slices and pointers are three different things. An array does not decay to a pointer as in C; it coerces only to a slice. A C parameter declared `int a[]` is imported as the pointer it really is.
- A fixed-size array is a value, like a struct: it can be assigned, passed and returned whole, and doing so copies it. C has no way to declare an array parameter or result by value, so an exported function cannot take or return one directly.
- There is no conversion from a slice to a pointer. `xs.ptr` is explicit, and nothing promises a terminator after a slice.
- Converting an arbitrary `const char[]` to a C string needs a copy to add the terminator. A library module, `cstr`, will provide that and the reverse.

### Enums

An enum is C's, except that it is a type of its own and does not mix with integers. In C an enumerator is an `int` and an enum converts to and from any integer, so nothing stops `c = 7;` or passing one enum for another.

```c
type Color = enum { RED, GREEN, BLUE };

Color c = RED;              // RED is a Color
int n = (int)c;
c = #to_enum(Color, n);     // checked: some enumerator has the value
```

- There is no implicit conversion in either direction. `c = 1;`, `c == 1` and `RED | BLUE` are errors.
- A cast converts an enum to a number.
- `#to_enum(T, n)` is the only way from an integer to an enum. C lets an enum hold a value that no enumerator has, which a `switch` that covers every enumerator would miss. It is a macro, and not a cast, since it is checked.
- Two values of one enum are compared, also with `<`, and used as a condition, as in C.
- C code can still return a value that no enumerator has. A `switch` with no `default` checks that its value has a case.
- An enum that comes from a C header is an integer type, for now, and so are its enumerators. Each has the type that the C compiler gives it: `enum m::color` is another name for `unsigned int` if no enumerator is negative and no type is written, as GCC and clang have it, though its enumerators are `int`. With any other type, `color - 1 > 0` would mean something else than in C. C headers use enums for sets of flags, `READ | WRITE`, whose value no enumerator has, and nothing in a header says which kind an enum is. This is not consistent with the enums written here, and may change.

### Enum unions

Plain C unions are unchanged. An `enum union` is a tagged union: the body is an ordinary union body, and the compiler adds and maintains the tag. A case with no data has type `void`.

```c
type Shape = enum union {
    float circle;
    struct { float w; float h; } rect;
    void empty;
};

Shape s = { .rect = { 2, 3 } };
Shape e = { .empty = {} };
```

is equivalent to this C (the names are illustrative):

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

An enum union is safe, as a Rust enum is: the only way to read a case is to `switch` on the value. There is no `s.rect` and no tag member.

The tag is an enum and follows C23's rules for one: `int`-compatible by default, or a fixed underlying type. As in C23, the fixed type must be an integer type and cannot itself be an enum.

```c
type Shape = enum union : uint8_t { ... };    // one-byte tag
```

### Switch

`switch` is C's, with one addition: a case can bind the payload of an enum union.

```c
switch (s) {
    case .circle(r): area = 3.14159f * r * r; break;
    case .rect(r):   area = r.w * r.h; break;
    case .empty:     area = 0;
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

- A case falls through into the next one unless something ends it, as in C. An earlier draft ended each case automatically and had a `fallthrough;` statement. That gave C text another meaning, which is not worth the `break`s it saves.
- The compiler warns where control falls through into a case. C23's `[[fallthrough]];` says that it is meant.
- Each case is a scope of its own, with or without braces. In C the whole `switch` is one scope, so a case can use a variable that an earlier one declares. That is not useful and a footgun: the `switch` can jump straight to the later case, past the initializer. Using such a name in a later case is an error, also when there is an outer variable of that name, so C text does not change its meaning. Only the scope is different: the variable itself lasts until the end of the `switch`, as in C, so a pointer to it is still good after control falls through into the next case.
- A case label sits directly inside the switch braces, never inside a nested statement, so Duff's device cannot be written.
- Control cannot fall through into a case that binds a payload, with or without `[[fallthrough]];`, since the value does not hold that case.
- Consecutive case labels with no body between them share one body: `case 1: case 2: ...`. Cases that bind payloads cannot be grouped this way.
- A switch over an enum or enum union must cover every case or have a `default`.
- A case of an enum union is written with a dot, `case .rect(r):`, as in Zig and Swift and as in the value `{ .rect = ... }`. A bare `rect(r)` would read as a call, would need the type of the operand before its names could be resolved, and would leave no way to tell a name to bind from a case if patterns are ever nested. An enumerator is an ordinary name in scope, as in C, and has no dot.
- Payload bindings are copies, like any other C binding. `case .rect(*r):` binds `r` as a pointer to the payload instead, as Zig's `|*r|` does, so `r.w = 3;` changes the value switched on.
- `break` in a case exits the switch, as in C. To leave an enclosing loop, name it, as in C2y's named loops (N3355):

```c
outer: for (size_t i = 0; i < n; i++) {
    switch (xs[i]) {
        case 0:  break outer;
        default: total += xs[i];
    }
}
```

## Other changes from C

- `type T = <type>;` replaces `typedef` and tags (see Type definitions).
- C23's standard attributes are kept.
- `typedef` and `goto` stay reserved. Using one is an error that names the replacement.
- Besides those between numbers, coercions are a fixed set of conversions that lose nothing. The compiler inserts them automatically: `T*` to `T*?`, adding `const`, any pointer to `void*`, and an array to a slice. They apply to an initializer, an assignment, an argument, a `return` and the parts of a braced initializer, and they chain: an `int*` can be passed as a `void*?`, and so can an `int*?`, as to C's `free`. As in C, pointers compared with `==` or `!=`, or selected by `?:`, may differ in type when one coerces to the other.
- Arithmetic is C's in full: the promotions, the conversions between operands of different types and on assignment, the types of literals and constants, `bool` as a number, and `int` as the type of a comparison. Stricter rules were tried, with no promotions, no implicit numeric conversions and literals that take their type from context. Each either gave the same text another result than C or needed exceptions of its own. What C leaves undefined is still checked, such as signed overflow and a floating value too large for the integer type it is converted to.
- A constant that does not fit the type it is assigned to is an error, as in `uint8_t c = 300;`, and a cast says that it is meant. What is obviously wrong should fail. The value of a variable converts as in C, since nothing says that it is wrong. `unsigned all = -1;` stays valid, being C's way to write every bit. A bit-field is stricter for the same reason: it stops the program for a variable too.
- A cast has C's semantics, also between pointer types, between integers and pointers, and to remove `const`. An earlier draft had casts make only safe conversions, with `#trunc` and a `ptr` module for the rest. Once numbers convert as in C, that split has little left to protect. A cast does not remove a check for null: what may be null, a `T*?` or an integer, converts only to a type that may be null too, so `(int*)malloc(n)` is an error.
- `.` reaches a member through a pointer, through any number of levels: `p.x`, and `pp.x` for a `Point**`. There is no `->`; writing it is an error that names `.`.
- Operands and arguments are evaluated from left to right. C leaves the order open, so the same program can behave differently with another compiler.
- Control must not be able to reach the end of a function that must return a value. The rule looks only at the shape of the body, and at whether a loop's condition is a constant that is true, as in `while (true)` with no `break`. This includes `main`: C returns 0 at its end, but that would be a special case for one name, and leaving out the `return` is an error here rather than another meaning.
- `int x; int x;` at module level is an error, though C allows it as a tentative definition. So is declaring a name `extern` and also defining it in the same module, whether apart or at once, as in `extern int f() { ... }`.
- Conditions accept what C accepts: a pointer, an optional or a number can be used directly in `if`, `while`, `!`, `&&` and `||`.
- `if` and `switch` can declare a variable in their condition, as in C2y (N3356): `if (int n = read(fd, buf); n > 0)` and `if (FILE*? f = open(path))`.
- `while` takes a declaration the same way: `while (int c = next(); c != end)` and `while (T*? p = next())`. Assignment is a statement, so the value that C assigns inside the condition needs somewhere to go. The declaration is evaluated before each iteration, as the condition is, and the variable is a new one each time. `do ... while (e);` does not take one: its condition comes after the body, where the variable would not be in scope.
- `loop { ... }` is an infinite loop, as in Rust. It says what `while (true)` and `for (;;)` say, which stay valid as they are C. `loop` is a keyword, so C that uses it as a name is rejected. The braces are required: `loop (n);` and `loop;` are expressions in C, and must not become loops.
- There is no comma operator, as `m[1, 2]` and `if (a, b)` are more often mistakes. The first and last parts of a `for` may be lists: `i++, j--`.
- There is no strict aliasing rule: pointers of different types may point to the same object, as with `-fno-strict-aliasing`.
- There is no `goto`. `defer` covers cleanup, and named `break` and `continue` cover nested loops. A label can only name a loop or a `switch`.
- Untagged unions stay in the language, for interop. They are C's: any member can be read, whichever was stored, and nothing checks it. A braced initializer gives exactly one member, and one that gives two is an error, where in C the last one wins.
- Bit-fields, `volatile`, `restrict` and `alignas` are kept as in C23, except that a value stored in a bit-field must fit. C drops the high bits silently. `x & 7` drops them on purpose.
- `const` is unchanged: everything is mutable unless declared `const`. It is placed as in C: `const char*` or `char const*` is a pointer to `const char`, and `char* const` is a `const` pointer.
- A `type` cannot name what is itself `const` or `volatile`: `type T = const int;` is an error, and `type T = const char*;` is not. These belong to the declaration of a variable, a parameter or a member, or to what a pointer or a slice points to, and a name would hide them from whoever reads `T x`.
- `static` is only for local variables, where it keeps C's meaning: the variable lives for the whole program and keeps its value between calls. It is not used for visibility. A declaration is private to its module when the module's `.clmi` leaves it out.
- `extern` declares a C symbol that has no header, such as a function written in assembly: `extern void context_switch(void* from, void* to);`. It is not needed for anything that comes from an `#include`. It works for variables too, such as a symbol defined by a linker script: `extern char __bss_start;`.
- The initialiser of a module-level variable must be a constant expression, as in C. No code runs before `main` to initialise globals.
- `main` can take its arguments as a slice, `int main(char*[] args)`, or none. C's `argc` and `argv` are an error, since `argv` ends in a null pointer that its type would have to allow.
- `main` is a special case: it is the program's entry point and is exported under that name without an attribute. The program's root module is the file given to the compiler to build, which for a package is `src/main.clm`.

## Defer

`defer` follows the C defer technical specification: block scoped, runs in reverse order at scope exit, reads variables when it runs, and its body cannot jump out. Where a question about it comes up, the specification answers it.

- It is a rewrite. Each exit from the block has the deferred statements written before it, and `return e;` keeps the value of `e` first. The checks on null and on variables with no value follow from that, with no rules of their own. Only names are not rewritten: they are those at the `defer`, so an inner variable of the same name is not captured.
- An error in a deferred statement is shown at the statement, once, with the exit where it happens if that is the reason for it. A warning is shown only if every exit has it: `defer use(p ?? q);` is useful if `p` can be null at one of them.
- `if (f) defer fclose(f);` runs at once, as in C, since the body of an `if` is a block. It is accepted with a warning: it is an easy mistake where `f` is an optional. `defer if (f) fclose(f);` is what is usually meant.

## Error handling

Error handling is result style: errors are values, a function that can fail says so in its return type, and there is a short form for propagating an error to the caller, which runs deferred statements. The short form is `try f()`, and ignoring an error is an error. The details are not designed yet.

## Building

There are two programs. `clamc` is the compiler: it turns one module into one C file, and starts no other program. `clam` builds a program: it finds the modules from the root's includes, writes a ninja file and runs ninja. Each module has two steps, `clamc` and then `cc`. Modules are compiled in parallel and, after a change, only those that read what changed. If the C of a module stays as it was, `cc` is not run on it. `clam check` only does the first step of each module, which finds every error in the Clam code.

`clamc` reads the interfaces of included modules from source, and writes a list of the files it read for ninja, as C compilers do. There is no compiled form of an interface, as there is in OCaml, so no module waits for another. The cost is that an interface, and the C headers it includes, are read again for each module that includes it.

A package is a directory with a `clam.toml`, and its root module is `src/main.clm`. `clam new` and `clam init` create one, and `clam check`, `clam build` and `clam run` without a file take the one that the working directory is in, as cargo does. A program of one file needs no package: its root is given by name.

```toml
[package]
name = "hello"
```

The name is that of the executable. It starts with a letter and has only letters, digits, `-` and `_`. There are no other keys yet, and one that is not known is an error, so that a misspelt key is not ignored. A manifest rather than a convention alone marks where a package starts, and is where its libraries and dependencies can be named later.

A workspace is a directory whose `clam.toml` lists packages below it, after cargo's:

```toml
[workspace]
members = ["examples/calc", "examples/life"]
```

- A member needs no `clam.toml`: without one it is named after its directory. It has the same layout, with `src/main.clm`, so that one can be added later and nothing moves. A package that is in no workspace needs one, as it marks where the package starts.
- Every member is built in the workspace's directory, with its files in `target/NAME` there, from wherever the command is given. So two members cannot have the same name.
- In a member, a command takes that package. Elsewhere in the workspace, `clam check` and `clam build` take every member, and `clam run` is an error if there is more than one. `-p NAME` chooses one, anywhere in the workspace.
- `members` has only paths, and no patterns such as `examples/*`, so that one that is misspelt is an error.
- A package with a `clam.toml` below a workspace that does not list it is on its own, with its own `target`. In cargo it is an error.
- A manifest is of a package or of a workspace, and not of both.

`clam run` gives the program what follows `--`, as in cargo.

## Build modes

There are three, as in Zig:

| Mode | Checks | Optimised | Debug information |
|---|---|---|---|
| Debug | kept | no | yes |
| ReleaseSafe | kept | yes | no |
| ReleaseFast | removed, and the operation is undefined, as in C | yes | no |

Debug information is what a debugger needs to show the source. The release modes have none by default, as in Rust.

The checks are for signed overflow, division by zero, everything C leaves undefined about shifts, an index out of bounds, a null operand of `!`, a value that does not fit in the bit-field it is stored in, a floating one that does not fit in the integer type it is converted to, and a value that is no enumerator's in a `#to_enum` or a `switch` on an enum. One that fails writes its position in the source and the reason to standard error, in both modes that have checks, and calls `abort`, which stops the program the same way on every target.

A check that constants make certain to fail, as in `x / 0`, is an error at compile time. As many mistakes as can be found then should be. Code that a constant condition leaves out is not looked at, so that a program can choose by `sizeof`.

A program that never fails a check behaves the same in all three. Unsigned arithmetic wraps in every mode, as in C. Floating arithmetic follows IEEE 754, as in C's Annex F, and has no checks. `a * b + c` is never fused into one operation, which C allows, so that it gives the same result in every mode.

## Compile time

- Constant evaluation is C23 `constexpr`.
- The target and build flags are exposed as constants in a built-in `target` module, resolved before anything else.

### Conditional compilation

Platform-specific code is selected per module:

```c
module os : OS = switch (target::os) {
    case target::OS_LINUX:   #include "os_linux";
    case target::OS_WINDOWS: #include "os_windows";
    default:                 #error "unsupported target";
};
```

- A `switch` in a module binding is evaluated at compile time. Only the selected arm is resolved and type checked, so other arms may refer to things that do not exist on this target.
- The selected module is checked against the signature, so callers cannot depend on platform-specific extras.
- A `switch` on a constant inside a function is an ordinary switch: every arm is type checked on every target.
- There is no statement-level compile-time branch. Platform-specific code goes in a selected module.

## Macros

This section is a sketch; the details are not settled.

`#name` invokes a macro. It is one token, with no space after the `#`. A macro is evaluated by the compiler and expands to an expression, a statement, a declaration or a module. The model is Swift's: macros are part of the language, not a text pass before it.

```c
module stdio = #include "<stdio.h>";
const unsigned char[] logo = #embed "logo.png";
log(#file, #line, "starting");
float f = #bitcast(float, bits);
```

An invocation has one of three forms, so the parser never needs to know which macro it is looking at:

- `#name`: no arguments.
- `#name` followed by one string literal: that is the single argument.
- `#name(a, b)`: a parenthesised argument list. More than one argument always needs this form.

Rules:

- Arguments are parsed with the ordinary grammar, as expressions or types, and checked against the macro's signature. A macro cannot introduce new syntax.
- An expansion is a complete piece of syntax of the kind its position requires. It is not text and is not rescanned.
- Line breaks mean nothing. A macro can appear in the middle of an expression.
- Attributes, `[[...]]`, are the counterpart for annotating a declaration.

Built-in macros:

| Macro | Expands to |
|---|---|
| `#include "name"`, `#include "<name>"` | A native module |
| `#include "<h.h>"`, `#include("<a.h>", "b.h")` | A module containing the declarations of one or more C headers |
| `#embed "path"` | The contents of a file, as `const unsigned char[]` |
| `#error "msg"`, `#warning "msg"` | A compile error or warning if the code is reached by the compiler |
| `#file`, `#line`, `#func` | The current file name, line number and function name |
| `#to_enum(T, x)` | The integer `x` as the enum `T`, checked to be the value of an enumerator |

Reinterpreting the bits of a value, `#bitcast(T, x)`, will also be a macro. As with Zig's `@bitCast`, the two types must have the same size and neither may be a pointer.

`#line` reads the current line, unlike C's directive of the same name, which sets it. `#define`, `#if`, `#ifdef`, `#pragma` and C's form of `#line` are errors that name the replacement.

Only built-in macros exist in the first version.

## Deferred

- `using` in a block.
- Compile-time function evaluation beyond `constexpr`.
- Compile-time reflection over types.
- Implicit module arguments, where the compiler finds the module for a functor or function by its module type (`xs.sort()` finding the ordering for `int`). Until then, functors are applied explicitly.
- User-defined macros. They would be declared with a signature, invoked with `#name` like the built-in ones, and be semantic and hygienic, not token based. How one is implemented (a substitution template as in C3, or code run by the compiler as in Swift) is undecided.
- A macro for setting the reported source position, as C's `#line` does.
- Destructuring a struct payload in a switch case: `case .rect({w, h}):`.
- An existing enum as the tag of an enum union: `enum union : ShapeKind { ... }`.
- C23 features the first version rejects, to be decided later: `_Atomic`, `_Generic`, `_BitInt`, variadic function definitions, flexible array members and variable-length arrays.
- An easy way to make a distinct type that is held by value, such as a `Fd` that is an `int` underneath but does not mix with one. An abstract type is used only behind a pointer, and a struct with one member works but is clumsy.
- A NUL-terminated slice type, as in Zig, so that a string known to be terminated can be passed to C without copying. Until then the `cstr` module copies.
- Conditional compilation below the level of a module. An attribute, `[[cfg(expr)]]`, was in an earlier draft and has been removed; a built-in macro may do this instead.

Nothing in the first version may depend on these. In particular, formatted printing uses C variadics with a compiler-checked format string.

## Open questions

1. Error handling: the spelling of the result type, what an error is (any enum, any type, or a member of a global set as in Zig), the layout (one candidate: a plain enum with zero reserved for success), and whether to take `catch` and `errdefer`.
2. How to fill an array, or a range of it, with a value other than zero. C3 has `{ [0..3] = 4 }`.
3. The syntax for a variable that is left uninitialised on purpose, like Zig's `undefined`.
4. Checks: whether part of a program can choose its own mode, as with Zig's `@setRuntimeSafety`.
