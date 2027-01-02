# Clam design draft

Status: first draft, 2026-12-24. The name is an anagram of Caml that starts with C. The commands are `clam`, `clamc` and `clam-lsp`, and the files are `.clm` and `.clmi`. Syntax in the examples is provisional; the decisions are in the prose.

## Goals

- An evolution of C23: same expressions, statements, types, layout and calling convention.
- Code that compiles as both C and Clam must behave the same in both. Clam may be stricter and reject what C allows, but must not give it another meaning.
- ABI compatible with C. Calling C is direct; being called from C is explicit. Not a source superset.
- An OCaml-style module system: structures, signatures, functors.
- Fix the well-known problems: null, untagged unions, NUL-terminated strings, cleanup, error handling.
- Borrow from Zig and C3 where they have already solved something.
- Where this document is silent, the default is C23 for the core language and OCaml for the module system. Where C23 is unclear or leaves a choice, it is what clang does.
- On C code, Clam may be stricter than C23 and clang, and never more lenient. What either of them rejects is an error, unless this document decides otherwise:

  ```c
  constexpr int N = (int)(1.5 + 2);   // fine: C23 leaves it open, and clang accepts it
  constexpr float A = 2147483647;     // error: a `float` rounds it, which C23 forbids, though clang accepts it
  constexpr double NAN = 0.0 / 0.0;   // error: clang rejects it
  ```

  An integer macro of a C header is an exception: it counts as its value, as nobody can edit the headers of the system ("An integer constant expression computes with integers").
- Separate, modular compilation: a module is compiled on its own, against the interfaces of the modules it includes.

## Non-goals

- No preprocessor and no textual inclusion.
- No Zig-style comptime where types are values. Generics come from type parameters and functors.
- No user-defined macros or reflection in the first version (see Deferred).

## C compatibility

- C here is the C of clang, with its extensions, such as an empty struct of size 0. Only clang is officially supported for now: what only GCC does, or only GCC warns of, is no reason to do anything ([below](#the-c-is-compiled-with-clang)). MSVC is not supported, and never will be: it is no reason to avoid anything.
- C headers are imported directly by the compiler, with `#include`. No bindings step.
- Nothing is visible to C unless it is exported. A function is exported by giving it a C name, and is then an ordinary C function with that symbol:

```c
[[export("mylib_connect")]]
int connect(Addr* addr) { ... }
```

- Every other symbol is mangled. The scheme is an implementation detail and not meant to be used from C.
- **The generated C has no undefined behaviour of its own**, also where all compilers do what one expects. What a program does wrong itself, as with a pointer that it casts, can still be undefined. For example, each function is called with exactly the type that it is defined with ([below](#the-c-has-the-type-behind-an-abstract-one)), and a struct of a header is the header's ([below](#the-c-uses-the-struct-of-the-header-and-an-array-in-it-is-still-a-value)).
- **The C checks what is taken for granted about its compiler**, with a `static_assert` for each size, offset and type that Clam worked with. `clang` can be another version than the one that reads the headers. Then a difference is an error of the build and not a wrong program. A cast that the program writes has no check, as it can differ on purpose.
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
- A file knows what the headers that it reaches say, and nothing else: those that it imports itself, and those that the modules it includes import, and so on. C has the same rule: a translation unit that includes only `declares.h` does not know what is in `struct s`, also if another file of the program includes `defines.h`. The type is still one, `struct s`, in every import.

  ```c
  // declares.h
  struct s;
  ```

  ```c
  // defines.h
  struct s { int x; };
  ```

  ```c
  // a.clmi
  module h = #include "declares.h";

  type Pair = struct { struct h::s first; struct h::s* second; }; // error: `declares.h` only declares `struct s`
  ```

  ```c
  // b.clmi
  module h = #include "defines.h";

  type Holder = struct { struct h::s inside; }; // fine: `defines.h` defines `struct s`
  ```

  ```c
  // main.clm
  module b = #include "b";
  module a = #include "a"; // read after `b`: the same error

  int main() {
      struct a::h::s v = { 1 }; // fine: `main` reaches `defines.h` through `b`
      return v.x - 1;
  }
  ```

  ```
  error: the size of `struct s` is not known
      ┌─ a.clmi:3:22
    3 │  type Pair = struct { struct h::s first; struct h::s* second; }; // error: `declares.h` only declares `struct s`
      │                       ^^^^^^^^^^^ size not known here
      = note: its header does not say what is in it, or uses something that is not implemented yet
      = help: use it behind a pointer: `struct s*`
  ```

  A module depends only on what it includes, so what it means is the same wherever it is included from, and what is found of it can be kept between compilations. The alternative was one pool of C types for each compilation, as before. Then `a.clmi` was accepted when `main` included `b` before it, and rejected in the other order.
- A typedef is a name of the type that it stands for, and each import has its own. Two imports that are opened with `using module` can both have one name for a type. The name is then ambiguous only if the two stand for different types. C allows a typedef to be declared again if it stands for the same type (C23 6.7p3), and headers rely on that for `size_t` and the like. The rule is for the names that C headers give. A `type` of Clam that two opened modules both have is ambiguous, as before.

  ```c
  // ints.h
  typedef int num;
  ```

  ```c
  // longs.h
  typedef long num;
  ```

  ```c
  // main.clm
  module stdio = #include "<stdio.h>";
  module stdlib = #include "<stdlib.h>";
  module ints = #include "ints.h";
  module longs = #include "longs.h";

  using module stdio;
  using module stdlib;
  using module ints;
  using module longs;

  size_t count = 3; // fine: `size_t` is `unsigned long` in both
  ints::num small = 1; // fine: the path says which
  num either = 3; // error: `num` is `int` in one and `long` in the other

  int main() { return 0; }
  ```

  ```
  error: `num` is ambiguous
      ┌─ main.clm:13:1
   13 │  num either = 3; // error: `num` is `int` in one and `long` in the other
      │  ^^^ ambiguous name
      = note: it is in both `ints` and `longs`
      = help: write its path, or choose one with `using ints::num;`
  ```

  The alternative was one symbol for all the typedefs of one name and one type. That puts the type in what identifies the symbol, and a symbol would then depend on the types of the other imports. With a symbol for each import, what an import declares depends only on its headers, so it can be kept between compilations as it is.
- If two imports see the same tag with definitions that are not compatible under C's rules, it is an error. This can happen when a header's contents depend on what was included before it. In C the same situation is undefined behaviour.
- The C that a module becomes includes the headers of what it uses, so a macro, or a function that a header defines, needs nothing in between. As in C, each module has its own copy of what a header defines as `static`, a variable too. Only the file that includes the header can use a `static` variable or function of it ("A `static` variable of a C header is used only in the file that includes it"). If a module, or the functors that it applies, use things from two imports that cannot be included in one C file, or that change what the other means, it is an error at the use, which names both headers. One of them can be moved into a module of its own.
- Declarations in the header are already macro-expanded by the time they are imported. Macro definitions are different: they are not declarations, so each one is imported by parsing its body as a C expression.
  - If the body is a constant expression, the macro becomes a `constexpr` constant: `EOF`, `O_RDONLY`.
  - If it is some other expression, the name stands for that expression, evaluated at each use: `stdout`, and `errno`, which can also be assigned to.
  - Macros with parameters, and macros whose body is not an expression, are not imported. A C function can wrap one that always takes the same types, as `WIFEXITED(status)` does. One that takes any type, as `MAX(a, b)` does, or a type or a member, as `offsetof` does, cannot be used for now.
- What a header forbids is an error at the use, with the text of the header. What it warns of is a warning:

  ```c
  // old.h
  __attribute__((unavailable("use `next`"))) int before(int n);
  __attribute__((error("too wide"))) int wide(int n);
  __attribute__((warning("careful"))) int reset(int n);
  ```

  ```c
  module old = #include "old.h";

  int main() {
      old::before(1);          // error: cannot use `before`, which its C header marks as `unavailable`
                               //   note: the header says: use `next`
      auto f = old::wide;      // error: cannot use `wide`, which its C header marks as `error`
                               //   clang would only have an error for a call
      auto g = old::reset;     // fine: this is no call
      return old::reset(1);    // warning: call of a function that its C header warns of
                               //   note: the header says: careful
  }
  ```

  Clang gives an error for a call of `wide` only if it makes machine code for the call. Whether a program is valid can't depend on that, so every use of such a name is an error. That does not decide about the warning either.
- A C name spelled like a keyword is written in backticks, as in Swift: ``ev.`type` ``. Any name can be written this way.

#### The C is compiled with clang

`clam` runs `clang`, and not `cc`, which is GCC on most Linux systems. Without a `clang` on the `PATH` it stops and says "`clang` is not on the PATH". The headers of C are read as clang reads them, and the C that comes out is meant for clang.

For example, glibc has functions with the type `_Float32`. To clang that is another name for `float`, and to GCC a type of its own. So in Clam it is a `float`, also in the type of a function:

```c
// half.h
#pragma once
typedef float _Float32; // as glibc has it for clang

static inline _Float32 half(_Float32 x) { return x / 2; }
```

```c
// main.clm
module c = #include "half.h";

int main() {
    float(float)* f = c::half; // fine: `_Float32` and `float` are one type
    return (int)f(1.0f);
}
```

Before this, `f` was an error, as no type was right for both compilers.

#### The C uses the struct of the header, and an array in it is still a value

```c
// row.h
struct row { int cells[3]; };
int sum(struct row row);
```
```c
// main.clm
module c = #include "row.h";

int main() {
    struct c::row row = { { 1, 2, 3 } };
    int[3] kept = row.cells;           // a copy, as an array is a value in Clam
    row.cells[0] = 10;                 // does not change `kept`
    row.cells = kept;                  // copied back, which C has no `=` for
    return c::sum(row) - 6;            // C gets its own `struct row`
}
```

The generated C says `struct row`, with the names of its members. It declares no struct of its own for it.

- **Why the header's:** C knows a struct by its declaration and not by its layout. With one of ours beside it, `sum` would be called with another type than it is defined with, and one object would be read as two types. Both are undefined behaviour (C23 6.5.3.3 and 6.5.1).
- **Why arrays stay values:** `kept = row.cells` means the same as for any other type, and the same in a struct of a header as in one of Clam. In the C, an element is used directly and a whole array is copied by its bytes. So the header's struct does not get in the way.
- **The cost:** the C of a module includes the header of each struct that it looks into, also of one that it gets from another module and does not name. Two headers that C cannot include together are then an error if a module uses a struct of each:

  ```c
  // a.h
  typedef struct { int a; } T;
  ```
  ```c
  // b.h
  typedef struct { char b; } T;
  ```
  ```c
  // main.clm
  module a = #include "a.h";
  module b = #include "b.h";

  int main() {
      a::T t = { 300 };
      b::T u = { 3 };                  // error: the C headers `a.h` and `b.h` conflict
      return t.a - u.b;
  }
  ```

  One of the two can be used in a module of its own.
- A struct with a `const` member in a member that has no name can only be pointed to, as C has no way to give that member its value alone.

Not taken:

- A struct of ours with the same layout, and a cast wherever the two meet. That is the undefined behaviour above, though all compilers do what one expects.
- Arrays as in C, where `row.cells` is a pointer to the first element in most places and cannot be assigned. That would make the C simpler. It would also give `int[3]` one meaning in a struct of a header and another in one of Clam, or bring back what Clam leaves out of C on purpose. If arrays follow C one day, this section is what changes.

## Errors and warnings

- An error is for code that is wrong: it breaks a rule of the language, has no meaning, or would mean something else in C.
- Code that is legitimate but pointless is accepted with a warning. Its meaning is clear, and only a part of it has no effect: `p ?? q`, `p!` and `p == nullptr` where `p` is never null.
- Code that is valid, but is often a mistake, is also a warning: a `case` that falls through with no mark, or `if (f) defer fclose(f);`.
- Finding out more about a value never makes valid code an error. After `if (!p) return;`, `p ?? q` is still accepted.
- Some code is checked more than once, as a deferred statement is at each exit. An error at any one of them is an error. A warning is given only if it holds at all of them, as what is pointless at one can be needed at another.
- Clam does not write again the analyses that C compilers have. `clamc` has libclang read the C that it generated, and shows what that finds about the program at the place in the module: a `printf` whose arguments do not fit its format, `x == x`, `x = x`, a comparison with a string literal, a function that always calls itself, `nullptr` among the arguments for the `...` of a function that a C header marks as `nonnull`, or a name that a C header marks as `deprecated`. It is the same whichever C compiler then builds the program. It is always a warning, so whether a program is valid does not depend on clang.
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
- A product in parentheses is a product. `a * (b)` could also be a type, that of a function that takes a `b` and returns an `a*`, but C means the product wherever `a` is a variable:

  ```c
  int cube(int x) {
      return (x * (x * x));   // a product, and not the type `x*(x* x)`
  }

  type Find = int*(int);      // a function type: nothing but a type can be here

  int main() {
      Find*? find = nullptr;
      return cube(2) - 8;     // 0
  }
  ```

  Nothing can be cast to a function type, and it has no size, so the type would only ever be an error there. The same goes for `f(a * b)` and `a < b > (c)`. With something in it that only a type has, as in `a*(int)`, it is a type. The alternative was to keep both readings for name resolution, as for `f(x)`. It would only matter for `typeof(a * (b))` with two types, which can be written with a name as `typeof(Find)`.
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
    type Stack = struct { int[64] items; int len; };
    Stack only = {};

    Stack* new() { only.len = 0; return &only; }
    void push(Stack* s, int x) { s.items[s.len] = x; s.len++; }
    bool pop(Stack* s, int* out) {
        if (s.len == 0) return false;
        s.len--;
        *out = s.items[s.len];
        return true;
    }
}
```

### Signatures

#### What an ascription hides

A structure that is given a signature has only what the signature lists.

```c
module type Counter {
    int next();
}

module counter : Counter {
    int count = 0;
    int next() { count++; return count; }
}

int main() {
    auto first = counter::next();   // 1
    return counter::count;          // error: `count` is not in `Counter`
}
```

`count` can so be renamed or removed without breaking a user, which is what the split into `.h` and `.c` is for in C.

As in OCaml, the order of the declarations does not matter, and a structure can have more than the signature asks for: `next` could be written above `count`. A signature describes what users need, not how the module is laid out.

#### A type that a signature leaves abstract

```c
module type Stack {
    type Stack;
    Stack* new();
    int size(Stack* s);
}

module array_stack : Stack {
    type Stack = struct { int len; };
    Stack empty = { 0 };
    Stack* new() { return &empty; }
    int size(Stack* s) { return s.len; }
}

int main() {
    auto s = array_stack::new();       // fine: a pointer
    array_stack::Stack copy;           // error: the size of `Stack` is not known
    return array_stack::size(s) + s.len;   // error: what is in a `Stack` is not known
}
```

Outside the module, `Stack` is an incomplete type, as `struct Stack;` is in C: it can be used only behind a pointer. If its size were in the interface, then adding a member to it would recompile every user, and a module could not be compiled from the `.clmi` files that it includes alone.

#### A type that a signature defines

A signature can give a type with its definition, so that users can hold it by value and see its members, as in an OCaml `.mli`.

```c
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}

module shape : Shape {
    int sum(Point* p) { return p.x + p.y; }
}

int main() {
    shape::Point p = { 1, 2 };
    return shape::sum(&p) - p.x - p.y;
}
```

`Point` is in scope in the body of `shape`, which does not write it again. See "What a module inherits from its signature" below.

#### Each module that is given a signature has its own types

```c
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}

module shape {
    type Point = struct { int x; int y; };
    int sum(Point* p) { return p.x + p.y; }
}

module s : Shape = shape;

int main() {
    s::Point own = { 1, 2 };
    auto a = s::sum(&own);        // fine
    return shape::sum(&own);      // error: expected `shape::Point*`, found `s::Point*`
}
```

`s::Point` and `shape::Point` have the same members and are two types, as in OCaml. The reason is what `Shape` leaves out. After the ascription, all that is known of `s` is what `Shape` says, and `Shape` says that there is a struct `Point` with these members. It does not say that this is `shape::Point`. A struct is known by its name, here `s::Point`, and not by its members, so without such an equation it is a type of its own. It is the same reason for which an abstract type is a new type, except that here the members are known too.

So two modules that are given one signature do not share the type either:

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point* p) { return p.x + p.y; }
```
```c
// main.clm
module shape = #include "shape";

module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}

module s : Shape = shape;
module t : Shape = shape;

int main() {
    s::Point own = { 1, 2 };
    return t::sum(&own);          // error: expected `t::Point*`, found `s::Point*`
}
```

A type that is not a struct has nothing to be known by but what it is. With `type Id = int;` in both `shape` and `Shape`, `s::Id` and `shape::Id` are both `int`. Neither does an alias make new types: after `module s = shape;`, `s::Point` is `shape::Point`.

To keep them one type, the ascription says so:

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point* p) { return p.x + p.y; }
```
```c
// other.clm
type Point = struct { int x; long y; };
```
```c
// main.clm
module shape = #include "shape";
module other = #include "other";

module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}

module s : Shape<Point = shape::Point> = shape;

module type Wrong = Shape<Point = other::Point>;     // error: `Point` is not defined as in the module type

int main() {
    s::Point own = { 1, 2 };
    return shape::sum(&own) - 3;                     // fine: `s::Point` is `shape::Point`
}
```

If the signature leaves a type abstract, any type can be given for it. If it defines the type, as here, only one with the same definition can, as in OCaml. Users of `Shape` count on a `Point` with an `int x` and an `int y`, and that has to stay true for `Shape<Point = T>`.

#### What a signature leaves out is hidden

A type that the signature leaves abstract is hidden, also where the module behind it can be seen, as in OCaml. To show it, the ascription says what it is:

```c
// ints.clm
type Item = int;
Item five = 5;
Item* first() { return &five; }
```
```c
// main.clm
module ints = #include "ints";

module type List {
    type Item;
    Item* first();
}

module hidden : List = ints;
module shown : List<Item = int> = ints;

int main() {
    auto a = *shown::first();     // fine: an `int`
    auto b = *hidden::first();    // error: the size of `Item` is not known
    return a - 5;
}
```

`List<Item = int>` is what OCaml writes as `LIST with type item = int`, so `shown` is its `module Shown : LIST with type item = int = Ints`.

Hiding is for the reader and not for the compiler. The code that is generated is the same for both, as `mono` knows that `Item` is `int`. What it gives is that users of `hidden` cannot come to depend on that, so `ints` can change it.

The alternative was to infer it, as `:` does in Standard ML: `module hidden : List = ints;` would give the type `List<Item = int>`, and only a `.clmi` would hide a type. The case for it is that whoever writes `main.clm` can see `ints` anyway, and that there would be less to write. It was not taken, for now:

- A module could not hide a type from others in its file, or from users of a file that has no `.clmi`.
- A change of `Item` in `ints` could break the users of `hidden`, though `List` stays the same.
- A type that is not shown by mistake is an error where it is used. One that is not hidden by mistake is not noticed.

It is the stricter of the two, so changing to the other later would break few programs.

#### What a module inherits from its signature

A module inherits what its signature defines, and defines what its signature leaves open. This is the same for a `module` with a body, the body of a functor, and a `.clm` with its `.clmi`.

```c
module type Buffer {
    type Item;                               // open
    type Stats = struct { int checks; };     // defined
    constexpr int LIMIT = 64;                // defined
    bool fits(int n, Stats* s);              // open
}

module buffer : Buffer {
    type Item = int;
    bool fits(int n, Stats* s) {             // `Stats` and `LIMIT` are inherited
        s.checks++;
        return n < LIMIT;
    }
}

module lacking : Buffer {                    // error: `Item` is missing
    bool fits(int n, Stats* s) { return n < LIMIT; }
}

module again : Buffer {
    type Item = int;
    type Stats = struct { int checks; };     // error: `Stats` is already defined by the signature
    bool fits(int n, Stats* s) { return n < LIMIT; }
}
```

OCaml inherits nothing: a `struct` has everything that its `sig` has, and an `.ml` everything that its `.mli` has. We differ because the second definition of a struct says nothing new, and a `.c` does not repeat its `.h` either.

**A type that is given with `<N = T>` is not inherited.** `S<N = T>` says what `N` has to be, and the module defines it:

```c
module type Buffer {
    type Item;
    bool fits(Item n);
}

module ints : Buffer<Item = int> {
    type Item = int;                         // an error if it is left out, or is not `int`
    bool fits(Item n) { return n < 64; }
}
```

If `Item` were inherited here, the body would use a type that neither it nor `Buffer` defines. It would come from the line with the ascription, which is easy to miss, above all in a functor, where it is `<Key = elem::Key>`. The same holds if `S` defines `N` itself, as in `Shape<Point = shape::Point>`: the body then has `type Point = shape::Point;`.

This has one odd result. `A` and `B` say the same to the users of a module, and a body for `A` defines `Item` where one for `B` inherits it. If `A` is changed to the form of `B`, the line in the body becomes an error and has to be removed:

```c
module type Buffer {
    type Item;
    bool fits(Item n);
}

module type A = Buffer<Item = int>;
module type B {
    type Item = int;
    bool fits(Item n);
}
```

The alternatives were:

- **Inherit nothing**, as OCaml. Every struct of a `.clmi` would be written twice.
- **Inherit everything**, also what `<N = T>` gives. The body of a functor would then have a `Key` that comes from nowhere.
- **Accept what is inherited if it is written again and agrees**, as OCaml requires it to be written. Going from `A` to `B` would then break no body. But the compiler would have to read the second definition, compare it with the first, and leave it out, only to accept something that says nothing new. It can be added later, and breaks no program.
- **Inherit structs, unions and enums, and write every `type N = T;` again.** `A` and `B` would be the same, but `type Id = int;` and `module tcp = #include "net/tcp";` in a `.clmi` would be written twice.

#### A module that already exists inherits nothing

In `module m : S = a;`, `a` is there already, so it must have everything in `S` itself, also what `S` defines.

```c
module type Buffer {
    type Item = int;
    constexpr int LIMIT = 64;
    bool fits(int n);
}

module plain {
    bool fits(int n) { return n < 32; }
}

module full {
    type Item = int;
    constexpr int LIMIT = 64;
    bool fits(int n) { return n < LIMIT; }
}

module a : Buffer = plain;    // error: `plain` has no `Item` and no `LIMIT`
module b : Buffer = full;     // fine
```

If `plain` inherited `LIMIT`, then `a::LIMIT` would be 64 and `a::fits(40)` false: the module would say something of itself that its code knows nothing of. If `full` had `LIMIT = 32`, that would be an error for the same reason. OCaml has the same rule. The argument of a functor also exists already, so it is checked in this way too.

#### A module type in a module type

A module type can be declared inside another one, and can use the types around it. Each module of the outer one then has its own version of the inner one:

```c
module type Store {
    type Item;
    Item* first();
    int size(Item* item);
    module type Source {
        Item* next();
    }
}

module filled(store : Store, source : store::Source) {
    int one() {
        return store::size(source::next());
    }
}

int main() {
    return 0;
}
```

`store::Source` asks for a `next` that returns a `store::Item*`. That is why `one` can give its result to `store::size`.

A module that is given `Store` must have a `Source` too, and it has to be the same: the same names with the same types, no fewer and no more.

```c
// numbers.clm
type Item = int;
Item kept = 3;
Item* first() { return &kept; }
int size(Item* item) { return *item; }

module type Source {
    Item* next();
    bool done();
}
```
```c
// main.clm
module numbers = #include "numbers";

module type Store {
    type Item;
    Item* first();
    int size(Item* item);
    module type Source {
        Item* next();
    }
}
module store : Store = numbers;    // error: module type `Source` is not the one in the module type

int main() {
    return 0;
}
```

A module may have more than its signature lists, and a module type may not. Something that is only a `Source` of `Store` has no `done`, so it is no `Source` of `numbers`. OCaml has the same rule.

Without the `done` it is accepted. The two need not be one declaration, as two files can each write their own.

### Nested modules

A module written inside another one sees the names of the module around it, without a path:

```c
int limit = 3;

module counter {
    int count = 0;
    bool full() { return count >= limit; }     // the `limit` of the file
}

module strict {
    int limit = 1;
    bool full(int n) { return n >= limit; }    // its own `limit`, which hides the other
}

int seen() { return counter::count; }          // from the outside, a path is needed
int wrong() { return count; }                  // error: cannot find `count` in this scope
```

This is how a block works in C: it sees what is around it, an inner name hides an outer one, and nothing comes out of it by itself. OCaml has the same rule. In Rust a nested module sees nothing of the one around it, and would write `super::limit`. That was not taken, as a nested module is a part of the file that it is in.

One thing differs from OCaml. A function sees all of its module, so a name that comes further down hides one outside:

```c
// main.clm
int step() { return 1; }

module counter {
    int next() { return step() + 1; }          // the `step` below, so 11

    int step() { return 10; }
}

int main() { return counter::next() - 11; }
```

In OCaml, `next` would call the first `step`, as nothing sees what is below it. A file works like this in Clam already, and a module in it is no different.

A file that is included is not nested, and sees nothing of the module that includes it:

```c
// counter.clm
int count = 0;
bool full() { return count >= limit; }         // error: cannot find `limit` in this scope
```
```c
// main.clm
int limit = 3;
module counter = #include "counter";

int main() { return counter::count; }
```

`counter.clm` is compiled once, by itself, however many modules include it, and each of them could have another `limit`. In C a header does see what is above its `#include`, so what it means depends on who includes it.

#### Inside, a module has everything, and outside only its module type

```c
module type Stack {
    type Item;
    void push(int value);
    Item* top();
}

module stack : Stack {
    type Item = struct { int value; };

    Item kept = { 0 };
    int pushed = 0;

    void push(int value) {
        kept = { value };
        pushed++;
    }

    Item* top() { return &kept; }
}

int pushed() { return stack::pushed; }         // error: cannot find `pushed` in module `stack`
int value() { return stack::top().value; }     // error: the size of `Item` is not known
```

This is what a `.clmi` does for a file, and OCaml has the same rule. A module can be hidden from the rest of its own file that way, and not only from other files.

In the body too, a path through the name of the module gives what the users of the module see:

```c
module type Stack {
    type Item;
    int value(Item* item);
}

module stack : Stack {
    type Item = struct { int value; };

    int value(Item* item) { return item.value; }

    int twice(Item* item) { return 2 * value(item); }          // fine
    int again(Item* item) { return 2 * stack::value(item); }   // error: expected `main::stack::Item*`, found `Item*`
}
```

`stack::value` takes a `stack::Item`, of which nobody knows here that it is the `Item` of the body. A name means the same wherever it is written, so `stack::value` is not special in the body. OCaml does not have the question, as `stack` can't be named in its own body unless it is a `module rec`, and there it has its module type too. The alternative was to have the name of a module stand for its body inside it. Then `stack::Item` would be two types in one file.

#### The interface declares it by its module type, and the file writes it

```c
// lib.clmi
module counter : {
    type Step = struct { int by; };
    int add(Step step);
};
```
```c
// lib.clm
module counter {
    int count = 0;

    int add(Step step) {
        count += step.by;
        return count;
    }
}

int seen() { return counter::count; }          // fine, this is the file of `counter`
```
```c
// main.clm
module lib = #include "lib";

int main() {
    lib::counter::Step step = { 2 };
    lib::counter::add(step);
    return lib::counter::count;                // error: cannot find `count` in module `counter`
}
```

`counter` could have been a file, with `module counter = #include "counter";` in `lib.clm`, and `main.clm` would not see a difference.

The body starts from what the `.clmi` declares, so `Step` is not written again. A `.clm` starts from its `.clmi` in the same way, and so does the body of a functor that the `.clmi` declares. OCaml inherits nothing in any of the three. The alternative was to inherit only where the module type is written at the body, as in `module counter : Counter { ... }`. Then a struct would be written twice, or the module type three times.

With a module type of its own, `module counter : Counter { ... }`, the body inherits from `Counter` alone, and what `Counter` shows is compared with the `.clmi`.

A body in an interface is an error, as a `.clmi` has no code. In OCaml that is a syntax error:

```c
// lib.clmi
module counter {                               // error: module defined in an interface
    int add(int n);
}
```

#### In a functor, each application has its own

```c
// main.clm
module type Any {
    type Key;
}

module holds(elem : Any) {
    int calls = 0;

    module pair {
        type Pair = struct { elem::Key a; elem::Key b; };

        elem::Key first(Pair pair) {
            calls++;
            return pair.a;
        }
    }
}

module ints {
    type Key = int;
}

module a = holds(ints);
module b = holds(ints);

int main() {
    a::pair::Pair pair = { 1, 2 };
    b::pair::Pair same = pair;                 // one type
    a::pair::first(pair);
    b::pair::first(same);
    return a::calls + b::calls - 2;            // two variables
}
```

A module in the body of a functor follows the rules of the body. `a::pair::Pair` and `b::pair::Pair` are one type, as the two applications are equal, and the functions and variables are there once for each application (["Each application has its own variables, and shares its types"](#each-application-has-its-own-variables-and-shares-its-types)). OCaml does the same.

What is an error in the body is one in the module too: an `extern` declaration, a use of the functor itself, and `pair` as the argument of a functor that `holds` applies.

#### No warning for what is not used

Nothing is said of a function or a type in a nested module that is neither used nor shown. OCaml has warnings for these, which can be turned off. Clam has none for a file either, so both would come together.

### Naming

By convention, modules are lower case, including functors and their parameters. Types are capitalised, and module types are in PascalCase, as `CellOf`. Functions and variables are lower case. Built-in types and names imported from C keep their own spelling.

### Functors

A functor is a module parameterised by modules. It is monomorphised at each application.

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted_set(elem : Ord) {
    type Set = struct { elem::Key[64] items; int len; };

    void insert(Set* set, elem::Key x) {
        int i = set.len;
        while (i > 0 && elem::compare(x, set.items[i - 1]) < 0) {
            set.items[i] = set.items[i - 1];
            i--;
        }
        set.items[i] = x;
        set.len++;
    }
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_set = sorted_set(int_ord);

int main() {
    int_set::Set s = {};
    int_set::insert(&s, 5);
    return s.len - 1;
}
```

#### The signature is the bound

There is no separate system of bounds. The body can use what the parameter's signature declares and nothing else, and is checked where the functor is written.

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module search(elem : Ord) {
    bool same(elem::Key a, elem::Key b) { return elem::compare(a, b) == 0; }   // fine
    bool equal(elem::Key a, elem::Key b) { return a == b; }                    // error
    int hash(elem::Key a) { return elem::hash(a); }                            // error: not in `Ord`
}
```

`equal` would work if `Key` were `int`, and is an error all the same. A C++ template would accept it, and fail for whoever first uses it with a struct, with an error inside code that they did not write.

#### An abstract type of the parameter is complete in the body

Elsewhere an abstract type can be used only behind a pointer. In a functor, `elem::Key` can be held by value:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module pick(elem : Ord) {
    elem::Key larger(elem::Key a, elem::Key b) {
        elem::Key best = a;
        if (elem::compare(b, a) > 0) best = b;
        return best;
    }
}
```

The functor is compiled once for each application, where the size of `Key` is known, so nothing about it has to be in an interface. The argument must then give a complete type, which is checked at the application.

#### The body declares nothing `extern`

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module c(elem : Ord) {
    type Pair = struct { int count; elem::Key key; };
    extern int puts(const char* text);
    extern void take(Pair pair);
    extern elem::Key shared;
}
```

```
error: `extern` declaration in a functor
    ┌─ main.clm:8:5
  8 │      extern int puts(const char* text);
    │      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ declared in the body of a functor
    = note: each application of a functor has functions and variables of its own, and C has only one of this name
    = help: declare it outside of the functor
```

The same error is given for `take` and `shared`.

- Each application of `c` is a module with its own functions and variables. An `extern` names one symbol of C, so every application would have the same one, and `take` and `shared` would have another type in each.
- The body can use an `extern` of the file, which is declared once: move `puts` above `c`.
- A module type can still declare a function `extern`, in the body or for a parameter, also one that takes a type of a parameter by value: `module type Sink { type Key; extern void put(Key key); }` and `module drain(sink : Sink) { void one(sink::Key key) { sink::put(key); } }`. The C function is that of the module that is given for `sink`. That module declares it `extern` itself, with the type that `Key` really is, and an array is rejected there.
- Not taken: allowing those whose type does not depend on a parameter. The rule would then need a reason for each declaration, and such a declaration loses nothing by being outside.

#### A functor cannot use a `static` variable or function of a C header

```c
// counter.h
static int counter = 5;
```

```c
// main.clm
module c = #include "<stdio.h>";
module h = #include "counter.h";

module type Counts {
    int counter;
}

module bump(by : Counts) {
    int up() {
        by::counter += 1;
        return by::counter;
    }
}

module a = bump(h);

int main() {
    auto up = a::up();
    c::printf(c"%d %d\n", up, h::counter);
    return 0;
}
```

```
error: a functor that uses a `static` variable of a C header is not supported
    ┌─ main.clm:16:17
 16 │  module a = bump(h);
    │                  ^ gives the functor `counter`, of which each C file has its own
    = note: the code of a functor is in another C file than the module that applies it
    = help: declare `counter` as `extern` in the header, and define it in one C file
```

- **What goes wrong.** In C, each file that includes `counter.h` has its own `counter`. The code of `a` is in another C file than that of `main`, so without the error this prints `6 5`: `a::up` adds to one `counter` and `main` reads another. Nothing in the program says that there are two.
- **Also in the body.** `h::counter` in the body of `bump` itself is the same error, there. So is a macro that uses the variable, such as `#define NEXT (counter + 1)`, and a `static` pointer that starts as `&counter`.
- **What the argument has is enough.** `bump(h)` is an error whatever the body does with `by::counter`. So is `bump(own)` after `module own : Counts = h;`, and an argument with a functor that makes a module with the variable. If `lib.clmi` has `module s : Counts;`, then `bump(lib::s)` is right: `lib.clm` cannot define `s` with such a variable ("A module of the interface has no `static` variable of a C header").
- **Fine:** a `static` variable that is `const` all through. Its value is the same in each copy. Its address is not: `&h::limit` in a functor is another pointer than in `main`, as it is in two C files that include the header.
- **Fine too:** `inline` and `static inline` functions, an `extern` variable, `sizeof(counter)` in a macro or an initializer of the header, as C does not read `counter` for it, and `h` as an argument whose module type does not name `counter`.
- **Alternative: share the variable.** `main` would pass the address of its `counter` to the code of the functor. Then `up` changes what `main` reads. It costs a pointer that has to be there before anything runs, and it does not help a `static` function that uses `counter`, which still has the copy of its own file.
- **Alternative: a copy for each file, as in C.** Nothing has to be done but to say so. But an application is written in `main.clm`, and the second C file is a choice of the compiler, which a program should not be able to see.

A `static` function that is not `inline` is an error in the same way, as it can keep state of its own:

```c
// ids.h
static int next(void) {
    static int n;
    return ++n;
}
```
```c
// main.clm
module c = #include "<stdio.h>";
module h = #include "ids.h";

module type Any {
    type Key;
}

module ids(elem : Any) {
    int fresh() {
        return h::next();
    }
}

module ints {
    type Key = int;
}

module a = ids(ints);

int main() {
    auto first = h::next();
    auto second = a::fresh();
    auto third = h::next();
    c::printf(c"%d %d %d\n", first, second, third);
    return 0;
}
```

```
error: a functor that uses a `static` function of a C header is not supported
    ┌─ main.clm:11:16
 11 │          return h::next();
    │                 ^^^^^^^ `next`, of which each C file has its own
    = note: the code of a functor is in another C file than the module that applies it
    = help: call `next` in a function outside of the functor, and use that function here
```

Without the error this prints `1 1 2`. With the help it is right, and prints `1 2 3`:

```c
// main.clm, with the same ids.h
module c = #include "<stdio.h>";
module h = #include "ids.h";

module type Any {
    type Key;
}

int next_id() {
    return h::next();
}

module ids(elem : Any) {
    int fresh() {
        return next_id();
    }
}

module ints {
    type Key = int;
}

module a = ids(ints);

int main() {
    auto first = h::next();
    auto second = a::fresh();
    auto third = h::next();
    c::printf(c"%d %d %d\n", first, second, third);
    return 0;
}
```

- **Only the declaration counts.** No one looks inside a function, so a change in the body of a C function never makes a Clam program wrong. A function is what C says of all its declarations together: `static int f(void); inline int f(void) { return 1; }` is `static` and `inline`.
- **In every way that a functor can reach it.** It is the same error in a macro, for `&h::next`, and for an argument whose module type names `next`. A module of a `.clmi` cannot have such a function from a header either ("A module of the interface has no `static` variable of a C header"). There the way out is a module in braces with a function that calls it.
- **Why: C++ modules.** There, an inline function or a template that other files use must not name a `static` function, whatever that one does, and an ordinary function can ([\[basic.link\]](https://eel.is/c++draft/basic.link), paragraphs 14 to 18, "exposure"). A `static` variable is the same, except for a constant whose value is used.
- **`static inline` is where Clam differs.** C++ rejects that too. But C headers are full of it, as [P2003](https://wg21.link/p2003r0) says of header units, and such a function is almost always a helper with no state.
- **What it costs.** `static int twice(int n) { return 2 * n; }` in a header is rejected in a functor, though it does no harm. And a `static inline` function that uses a `static` variable is missed, as below.
- **Not taken: looking in the body.** It would find both. But it cannot be complete, as the function can call one whose body is in a C file, and then the body of a C function decides whether a Clam program is right.
- **Not taken: allowing every function.** `ids` with `h::next()` in its body would then print `1 1 2`, with nothing in the program that says why.

This is what is missed. The functor does not name `counter`, only a `static inline` function that uses it:

```c
// counter.h
static int counter = 5;
static inline int bump(void) { return ++counter; }
```
```c
// main.clm
module c = #include "<stdio.h>";
module h = #include "counter.h";

module type Any {
    type Key;
}

module counts(elem : Any) {
    int up() {
        return h::bump();
    }
}

module ints {
    type Key = int;
}

module a = counts(ints);

int main() {
    auto first = a::up();
    auto second = h::bump();
    c::printf(c"%d %d %d\n", first, second, h::counter);
    return 0;
}
```

It compiles and prints `6 6 6`, as the code of `a` and `main` each count in a `counter` of their own. With one `counter` it would be `6 7 7`. A `static` variable in the function itself, `static inline int next(void) { static int n; return ++n; }`, is missed in the same way.

#### What the argument gives for it has nothing `const` by value

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sort(elem : Ord) {
    void swap(elem::Key* a, elem::Key* b) {
        elem::Key old = *a;
        *a = *b;
        *b = old;
    }
}

module id_ord {
    type Key = struct { const int id; };
    int compare(Key a, Key b) { return a.id - b.id; }
}

module text_ord {
    type Key = const char*;
    int compare(Key a, Key b) { return *a - *b; }
}

module ids = sort(id_ord);        // error: `Key` has a `const` member
module texts = sort(text_ord);    // fine: the pointer can be assigned
```

`*a = *b` is checked once, without knowing what `Key` is. With `id_ord` it would write to a `const` member, which nothing in `sort` could have warned of. The other choices were to forbid assigning an `elem::Key`, so that no functor could sort, or to let a signature say whether its type can be assigned. The second can be added later, so for now such a type is rejected at the application.

#### No constant depends on the parameter

`sizeof(elem::Key)` is an ordinary value in the body, and not a constant.

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module store(elem : Ord) {
    size_t bytes(size_t n) { return n * sizeof(elem::Key); }    // fine: a value
    type Four = struct { elem::Key[4] items; };                 // fine: the length is 4

    type Raw = struct { char[sizeof(elem::Key)] bytes; };       // error
    type Size = enum { SIZE = sizeof(elem::Key) };              // error
    static_assert(sizeof(elem::Key) <= 16);                     // error
}
```

A `case sizeof(elem::Key):` is an error too. The body is checked once, when the number is not known. That leaves two ways to allow these, and both are bad:

- **Compare the expressions.** Is `char[sizeof(elem::Key)]` the same type as `char[sizeof(elem::Key) * 1]`? Without the number, the checker could only compare how the two are written. It would need rules for which expressions count as equal.
- **Wait for the application.** The `static_assert` above holds for an `int` and fails for a large struct. Its error would appear for whoever applies `store`, inside a body that was already accepted. This is what the signature as a bound is there to prevent.

For the same reason, a signature cannot ask for a constant without saying what it is:

```c
module type Config {
    constexpr int SIZE;                                // error: a constant needs a value
}

module ring(cfg : Config) {
    type Ring = struct { int[cfg::SIZE] items; };      // cannot be written
}
```

With a value, `constexpr int SIZE = 64;`, every argument would have the same one. What can be written is a size that is known when the program runs:

```c
module type Config {
    int size;
}

module ring(cfg : Config) {
    type Ring = struct { int[] items; };               // a slice, that the user supplies
    bool fits(Ring* r) { return r.items.len >= cfg::size; }
}
```

This costs an indirection that an inline array does not have. If that turns out to matter, a constant of the parameter could be allowed by its name alone, as in Rust, where `[T; N]` is accepted and `[T; N + 1]` is not. Two such types are the same when they have the same name in them, so nothing is computed. Only programs that are errors today would change, so it can be added later.

#### A module type for what a functor makes

A functor is not a module. Applying it makes one, and that module can be given a module type, like any other. It is written after the parameters of the functor, so that every application gets it.

Without one, users of the application see everything in the body:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;
    bool holds(Cell* c, elem::Key k) { checks++; return elem::compare(c.key, k) == 0; }
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_cell = cell(int_ord);

int peek(int_cell::Cell* c) { return c.key + int_cell::checks; }    // fine
```

With `: CellOf<Key = elem::Key>` after the parameters, they see only what `CellOf` lists:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Key;
    type Cell;
    bool holds(Cell* c, Key k);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
    type Key = elem::Key;
    type Cell = struct { Key key; };
    int checks = 0;
    bool holds(Cell* c, Key k) { checks++; return elem::compare(c.key, k) == 0; }
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_cell = cell(int_ord);

bool is_five(int_cell::Cell* c) { return int_cell::holds(c, 5); }   // fine
int peek(int_cell::Cell* c) { return c.key; }                       // error: what is in a `Cell` is not known
int count() { return int_cell::checks; }                            // error: `checks` is not in `CellOf`
```

So `int_cell` is what it would be if `cell` were written out for `int_ord` by hand:

```c
module type CellOf {
    type Key;
    type Cell;
    bool holds(Cell* c, Key k);
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_cell : CellOf<Key = int> {
    type Key = int;
    type Cell = struct { Key key; };
    int checks = 0;
    bool holds(Cell* c, Key k) { checks++; return int_ord::compare(c.key, k) == 0; }
}
```

The module type can use the parameters, as `elem::Key` does above. `Key` has to be given there. With `: CellOf` alone, `int_cell::Key` would be hidden, and `holds(c, 5)` an error, as nobody outside would know that `5` is a `Key`. `Cell` is left out on purpose, so it stays hidden.

`type Key = elem::Key;` is in the body because `CellOf` leaves `Key` open, and `<Key = elem::Key>` only says what it has to be. In OCaml the functor is:

```ocaml
module type ORD = sig type key val compare : key -> key -> int end
module type CELL_OF = sig type key type cell val holds : cell -> key -> bool end

module Cell (Elem : ORD) : CELL_OF with type key = Elem.key = struct
  type key = Elem.key
  type cell = { key : key }
  let holds c k = Elem.compare c.key k = 0
end
```

`CellOf<Key = elem::Key>` does the job of `CELL_OF with type key = Elem.key`, in the syntax of Rust's `Iterator<Item = u32>`, because a reader of C has seen the angle brackets and not `with type`.

The body has from the start what the module type defines in full, as a `.clm` has it from its `.clmi`. Defining it again is an error:

```c
module type Ord {
    type Key;
}

module type CellOf {
    type Cell;
    type Pair = struct { Cell* first; Cell* second; };
    bool both(Pair* pair);
}

module cell(elem : Ord) : CellOf {
    type Cell = struct { elem::Key*? key; };
    type Pair = struct { Cell* first; Cell* second; };              // error: `Pair` is already defined by the module type of the functor
    bool both(Pair* pair) { return pair.first == pair.second; }
}
```

In OCaml the body writes `Pair` again, and the two are compared. Clam has one rule for a `.clmi`, a module and a functor, and a definition is written once.

An `extern` function in the module type of a functor is an error, as the body can't declare one.

A module type can also be written in place, which is OCaml's `sig ... end`: `module cell(elem : { type Key; int compare(Key a, Key b); })`. This saves a name that is used once.

#### A functor in a `.clmi`

A functor is declared by its header and its module type, with no body.

```c
// coll.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type MaxOf {
    type Key;
    Key max(Key a, Key b);
}

module max(elem : Ord) : MaxOf<Key = elem::Key>;
```
```c
// coll.clm
module max(elem : Ord) {
    type Key = elem::Key;
    Key max(Key a, Key b) { return elem::compare(a, b) > 0 ? a : b; }
}
```

```c
// main.clm
module coll = #include "coll";

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_max = coll::max(int_ord);

int main() { return int_max::max(2, 3) - 3; }
```

The definition need not have a module type, as the interface says what users see. `MaxOf` leaves `Key` open, so the body defines it. The module type is required in the `.clmi`: without it, users would know that there is a `max`, and not what is in it.

A parameter can have another name, as in OCaml, since nobody outside uses it. It can also ask for less than the interface says:

```c
// less.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type Second {
    type Key;
    Key second(Key a, Key b);
}

module second(elem : Ord) : Second<Key = elem::Key>;
```
```c
// less.clm
module type HasKey {
    type Key;
}

module second(e : HasKey) {
    type Key = e::Key;
    Key second(Key a, Key b) { return b; }
}
```

Whoever applies `second` gives it an `Ord`, and an `Ord` has all that a `HasKey` has. The body can use only what its own parameter asks for, so `e::compare` is an error in it.

To ask for more is an error, as `coll::max` below can be applied to a module that has no `compare`:

```c
// more.clmi
module type HasKey {
    type Key;
}

module type MaxOf {
    type Key;
    Key max(Key a, Key b);
}

module max(elem : HasKey) : MaxOf<Key = elem::Key>;
```
```c
// more.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module max(e : Ord) {
    type Key = e::Key;
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
```

```
error: parameter `e` asks for something that the interface does not declare
    ┌─ more.clm:6:16
  6 │  module max(e : Ord) {
    │                 ^^^ not every argument has this
    = note: `compare` is not in the interface
```

This is OCaml's rule for both, and what matching a module with its module type is everywhere: it can have more, and not less. The alternative was to ask for the same module type, so that a header means one thing in both files. It would forbid programs in which nothing can go wrong, such as a file that writes down what it really needs.

The body inherits what the module type in the interface defines, as for every `.clmi`. So a parameter has to ask for what that is made of:

```c
// table.clmi
module type Entry {
    type Key;
    type Value;
}

module table(entry : Entry) : {
    type Pair = struct { entry::Key* key; entry::Value* value; };
    int size();
};
```
```c
// table.clm
module table(e : { type Key; }) {
    int size() { return 0; }
}
```

```
error: parameter `e` does not ask for `Value`, which the body needs
    ┌─ table.clm:1:18
  1 │  module table(e : { type Key; }) {
    │                   ^^^^^^^^^^^^^ does not have the `Value` of the interface
    = note: the body inherits `Pair`, which the interface defines with `entry::Value`
```

In OCaml the body writes `Pair` again, and that is an error too, as there is no `E.value`.

A struct, a union, an enum or an enum union that the interface's parameter defines is, in the body, what the definition's parameter has under that name. There it can be abstract:

```c
// line.clmi
module type Pointed {
    type Point = struct { long x; long y; };
}

module lines(entry : Pointed) : {
    type Line = struct { entry::Point from; entry::Point to; };
    entry::Point* start(Line* line);
};
```
```c
// line.clm
module lines(e : { type Point; }) {
    e::Point* start(Line* line) { return &line.from; }
}
```

The `Line` of the body has two members of the type `e::Point`. `line.from.x` is an error in it, as `e` does not say what is in a `Point`. This is OCaml's rule, where the body writes `type line = { from : E.point; to_ : E.point }`. The alternative was to give the body the struct of the interface. But `line.clm` can apply `lines` to a module with any `Point`, as `e` asks for no more, and its `Line` would then not have the `Point` of the argument.

What is inherited differs from what OCaml's body can write in two ways. Both come from a type in Clam being what it stands for, and not the name that was written, as with a `typedef` in C.

**A type that the interface's parameter gives as another can be left out in the definition.** `entry::Value` is only a name for `long` here:

```c
// table.clmi
module type LongEntry {
    type Key;
    type Value = long;
}

module table(entry : LongEntry) : {
    type Pair = struct { entry::Value value; int after; };
    long get(Pair* pair);
};
```
```c
// table.clm
module table(e : { type Key; }) {
    long get(Pair* pair) { return pair.value; }
}
```

This is right, and `value` is a `long` also in an application in `table.clm` to a module with another `Value`. In OCaml the body has to write `Pair`, and there is no `E.value` for it. It could write `int64`, which is what Clam's body inherits.

**A type that the interface's parameter says is another one is that one.** `second::Key` is `first::Key` in the interface, but `b` does not say so:

```c
// pairs.clmi
module type HasKey {
    type Key;
}

module pairs(first : HasKey, second : { type Key = first::Key; }) : {
    type Pair = struct { second::Key* key; int after; };
    first::Key* key(Pair* pair);
};
```
```c
// pairs.clm
module pairs(a : { type Key; }, b : { type Key; }) {
    a::Key* key(Pair* pair) {
        b::Key* same = pair.key;
        return pair.key;
    }
}
```

```
error: mismatched types
    ┌─ pairs.clm:3:24
  3 │          b::Key* same = pair.key;
    │                         ^^^^^^^^ expected `b::Key*`, found `a::Key*`
```

`a::Key` and `b::Key` cannot be one type in this body: `pairs.clm` can apply `pairs` to two modules with different keys, as `b` allows it. So `key` has to be a pointer to one of the two, and `return pair.key;` is right only with `a::Key`. With `b : { type Key = a::Key; }`, as in the interface, they are one type and both lines are right. In OCaml the body writes `Pair` and picks one itself.

The definition can have a module type of its own, and it need not be the one of the interface. The body is checked against its own module type, and the result against the one of the interface. So it can show more than users see, or define a type that is abstract for them.

**The file that defines a functor sees what its definition shows.** That is its own module type or, without one, everything in the body. Every other file sees what the interface says:

```c
// inside.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Cell;
    Cell* only();
}

module cell(elem : Ord) : CellOf;
int count();
```
```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// inside.clm
module int_ord = #include "int_ord";

module cell(elem : Ord) {
    type Cell = struct { int count; };
    Cell the_only = { 3 };
    Cell* only() { return &the_only; }
}

module mine = cell(int_ord);

int count() { return mine::only().count + mine::the_only.count; }
```
```c
// main.clm
module inside = #include "inside";
module int_ord = #include "int_ord";
module a = inside::cell(int_ord);

int main() { return inside::count() - 6; }     // `a::only().count` is an error here
```

It is the same as for the rest of a `.clmi`: `type Cell;` there hides from the users what is in a `Cell`, and not from the `.clm`. OCaml does the same, as an `.ml` does not see the module types in its `.mli`.

`cell(int_ord)::Cell` is still one type in the whole program. If a third file has `module a = inside::cell(int_ord);` and `inside.clm` includes it, then `a::Cell` is `mine::Cell` in `inside.clm`, and its `count` can be read there.

It is also one type if the third file applies `cell` in the body of a functor of its own:

```c
// store.clmi
module type HasKey {
    type Key;
}

module type CellOf {
    type Cell;
    Cell* only();
}

module cell(elem : HasKey) : CellOf;
int count();
```
```c
// user.clm
module store = #include "store";

module index(key : store::HasKey) {
    module cells = store::cell(key);
}
```
```c
// ints.clm
type Key = int;
```
```c
// store.clm
module user = #include "user";
module ints = #include "ints";

module cell(elem : HasKey) {
    type Cell = struct { int count; };
    Cell the_only = { 3 };
    Cell* only() { return &the_only; }
}

module mine = cell(ints);
module theirs = user::index(ints);

int count() {
    mine::Cell* cell = theirs::cells::only();
    return cell.count;
}
```

`theirs::cells` is `cell(ints)`, though no file has that application for it. `user.clm` only knows `cells::Cell` as an abstract type, and `store.clm` knows the struct. The names in a module stay those that its own file sees: `theirs::cells::the_only` is an error in `store.clm`, as `user.clm` has no such name in `cells`.

The alternative was to give an application in the `.clm` the module type of the interface too, so that writing it or leaving it out means the same. But then a functor would hide something from the file that it is written in, which nothing else does.

#### Another functor can define the one of a `.clmi`

```c
// sigs.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type MaxOf {
    type Key;
    Key max(Key a, Key b);
}
```
```c
// impl.clm
module sigs = #include "sigs";

module max(e : sigs::Ord) {
    type Key = e::Key;
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
    int more() { return 1; }
}

module any(e : { type Key; }) {
    type Key = e::Key;
    Key max(Key a, Key b) { return a; }
}

module least(e : sigs::Ord, limit : sigs::Ord) {
    type Key = e::Key;
}
```
```c
// lib.clmi
module sigs = #include "sigs";

module max(elem : sigs::Ord) : sigs::MaxOf<Key = elem::Key>;
```
```c
// lib.clm
module impl = #include "impl";
module int_ord = #include "int_ord";
module max = impl::max;
module mine = max(int_ord);

int one() { return mine::more(); }
```
```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// main.clm
module lib = #include "lib";
module int_ord = #include "int_ord";
module ints = lib::max(int_ord);

int main() { return ints::max(3, 2) - 3; }
```

So a library can put its functors in files of its own, and show them in one `.clmi`. `lib::max` shows what `lib.clmi` says: `ints::more` is an error.

In `lib.clm`, `max` is `impl::max`, as in OCaml. So `mine` has a `more` there, and its types are those of `impl::max(int_ord)`. If an abstract type of `lib::max(int_ord)` comes back to `lib.clm` from another file, it is that type too.

For all others, `module max = impl::max;` means the same as a body that applies `impl::max` to `elem` and has everything from that. It has to match the declaration as a definition with a body does: it can ask for less, as `impl::any` does, and make more. With `module max = impl::least;` it is this error:

```
error: functor `max` has 2 parameters but its declaration in the interface has 1
    ┌─ lib.clm:3:14
  3 │  module max = impl::least;
    │               ^^^^^^^^^^^ expected 1 parameter, found 2
```

A functor cannot be defined as itself, also not through another file. If `other.clm` has `module g = lib::max;`, and `other.clmi` declares that `g`, then `module max = other::g;` is an error in both files:

```
error: functor `max` is defined as itself
    ┌─ lib.clm:2:14
  2 │  module max = other::g;
    │               ^^^^^^^^ this leads back to `lib::max`
    = note: `other::g` is defined as `lib::max`
```

OCaml accepts the program above too. It compiles each file of the circle, and fails when it links the program.

#### A module type can declare a functor

```c
// sigs.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type SetOf {
    type Key;
    type Set;
    Set* single(Key* key);
}

module type Collections { module sorted(elem : Ord) : SetOf<Key = elem::Key>; }
```
```c
// coll.clm
module sigs = #include "sigs";

module sorted(elem : sigs::Ord) {
    type Key = elem::Key;
    type Set = struct { Key*? only; };

    Set set = {};
    int made = 0;

    Set* single(Key* key) {
        set.only = key;
        made += 1;
        return &set;
    }
}
```
```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// main.clm
module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module c : sigs::Collections = coll;
module ints = c::sorted(int_ord);

int main() {
    int three = 3;
    ints::Set*? set = ints::single(&three);
    return set == nullptr ? 1 : 0;
}
```

So `Collections` says what a library of collections has to have, and `coll` can be replaced by another one in one line. `ints` has what `SetOf` says. `ints::made` is an error:

```
error: cannot find `made` in module `ints`
    ┌─ main.clm:7:28
  7 │  int count() { return ints::made; }
    │                             ^^^^ not found in `ints`
```

`c::sorted` is a functor of its own, as each abstract type of `c` is a type of its own. With `module direct = coll::sorted(int_ord);`, a `direct::Set*` is no `ints::Set*`, as in OCaml:

```
error: mismatched types
    ┌─ main.clm:8:44
  8 │  ints::Set* same(direct::Set* set) { return set; }
    │                                             ^^^ expected `main::c::sorted(int_ord)::Set*`, found `coll::sorted(int_ord)::Set*`
```

If they were one type, a program could rely on `coll` being behind `c`.

The functor in the module can ask for less than the module type says, and make more. This one can be in the place of the `sorted` above, as whoever has an `Ord` has a `HasKey`:

```c
// less.clm
module type HasKey { type Key; }

module sorted(e : HasKey) {
    type Key = e::Key;
    type Set = struct { Key*? only; };

    Set set = {};

    Set* single(Key* key) {
        set.only = key;
        return &set;
    }
}
```

But it can't ask for more. If its parameter also needs an `int hash(Key key);`, nobody who sees only `Collections` knows that they have to give one:

```
error: parameter `sorted::elem` asks for something that the module type does not declare
    ┌─ main.clm:4:32
  4 │  module c : sigs::Collections = coll;
    │                                 ^^^^ not every argument has this
    = note: `hash` is not in the module type
```

A module type inside a module type has to be the same, with nothing more and nothing less. So have the functors in it.

If `Collections` has `module again = sorted;` too, then `again` in the module must be another name for its `sorted`, and not a functor that only looks the same. OCaml says so too.

#### A module that a `.clmi` declares by its module type

In a module type, `module m : S;` declares a module by its module type alone, as OCaml's `module M : S` does.

```c
// lib.clmi
module type Log {
    void line(const char* text);
}

module log : Log;
```
```c
// file_log.clm
module stdio = #include "<stdio.h>";

void line(const char* text) { stdio::puts(text); }
```
```c
// lib.clm
module file_log = #include "file_log";
module log : Log = file_log;
```

```c
// main.clm
module lib = #include "lib";

int main() {
    lib::log::line(c"started");
    return 0;
}
```

Users of `lib` write `lib::log::line(c"started")` and do not learn that it is `file_log`, so `lib` can change to another one. Writing `module log = #include "file_log";` in the `.clmi` instead would tell them, and give them everything in it.

The compiler looks up which module it is in `lib.clm`, only to generate code. So `lib::log::line` is a direct call of the function in `file_log`, and users are still checked against `lib.clmi` alone.

#### A module of the interface has no `static` variable of a C header

```c
// counter.h
static int counter = 5;
```
```c
// lib.clmi
module type Counts {
    int counter;
}

module s : Counts;

void add();
```
```c
// lib.clm
module h = #include "counter.h";

module s = h;

void add() {
    h::counter += 1;
}
```
```c
// main.clm
module c = #include "<stdio.h>";
module lib = #include "lib";

int main() {
    lib::add();
    c::printf(c"%d\n", lib::s::counter);
    return 0;
}
```

```
error: a module of the interface with a `static` variable of a C header is not supported
    ┌─ lib.clm:4:12
  4 │  module s = h;
    │             ^ has `counter`, of which each C file has its own
    = note: each file that includes this one would use a copy of its own
    = help: declare `counter` as `extern` in the header, and define it in one C file
```

- **What goes wrong.** In C, each file that includes `counter.h` has its own `counter`. `add` changes the one of `lib.clm`, and `main` reads its own, so without the error this prints 5 and not 6. `lib.clmi` promises one variable, and does not say that a header is behind it.
- **A `static` function that is not `inline` is the same.** If `Counts` names one of the header, `main` would call its own copy, with its own state ("A functor cannot use a `static` variable or function of a C header"). The help there is a module in braces with a function that calls it.
- **However the header gets there.** It is the same error for `module own : Counts = h; module s = own;`, for an `inner` in `module s { module inner = h; }`, for what a functor makes, and for a functor that the `.clmi` declares, if what it makes has such a variable.
- **Fine:** a variable that is `const` all through, as each copy has the same value; an `extern` variable, of which there is one; other functions, `static inline` ones too; and a header whose `static` variable the module type does not name. In `lib.clm` itself, `module own : Counts = h;` is fine too, if the interface does not have `own`.
- **Alternative: share the variable by its address.** `lib` would give other files a pointer to its `counter`, and `lib::s::counter` would go through that. Then a variable of a module is sometimes one more step away, which depends on what is in the `.clm`, and the type `Counts` cannot say so. A header with an `extern` variable does the same in the open.

#### A `static` variable of a C header is used only in the file that includes it

```c
// counter.h
static int counter = 5;                      // each C file that includes this has its own
```
```c
// lib.clmi
module h = #include "counter.h";             // the `#include` is in `lib`, so `h::counter` is of `lib`

void add();
```
```c
// lib.clm
void add() {
    h::counter += 1;                         // fine: the copy of `lib`, now 6
}
```
```c
// main.clm
module c = #include "<stdio.h>";
module lib = #include "lib";

int main() {
    lib::add();                              // changes the copy of `lib`
    c::printf(c"%d\n", lib::h::counter);
    return 0;
}
```

```
error: using a `static` variable of a C header through another file is not supported
    ┌─ main.clm:6:24
  6 │      c::printf(c"%d\n", lib::h::counter);
    │                         ^^^^^^^^^^^^^^^ `counter`, of which each C file has its own
    = note: `lib` includes the header, and is another C file than this one
    = help: include the header here for a copy of its own, or use `counter` in a function of `lib`
```

- **What goes wrong.** Each C file that includes `counter.h` has its own `counter`. `add` changes the one of `lib`, and `lib::h::counter` would read the one of `main`, so without the error this prints 5 and not 6. In C, the two `#include` lines are there to see. In Clam there is one, and `lib::h::counter` looks like the variable of `lib`.
- **One rule for all of these.** The code that uses such a name has to be in the C file that the name is from. A functor has a C file of its own ("A functor cannot use a `static` variable or function of a C header"), and who uses a module of the interface is in another file than who defines it ("A module of the interface has no `static` variable of a C header"). Here it is the file with the `#include`.
- **However the name gets here.** It is the same error after `module s = lib::h;`, `module s : Counts = lib::h;` or `using module lib::h;`, for a module in braces of `lib`, and for what a functor of `lib` makes. If two `using`s bring in `counter` from here and from `lib`, it is an error too, in any order.
- **A file that only has the `#include` is another file too.** If `wrap.clm` is just `module h = #include "counter.h";`, then `wrap::h::counter` is an error in each file that includes `wrap`. Two of them would each have a `counter` of their own by that one name.
- **The header is one module, whoever includes it.** If `liba` and `libb` both have `module stdio = #include "<stdio.h>";`, then after `using module liba;` and `using module libb;` the name `stdio` is not ambiguous. Only for something `static` does it matter which file has the `#include`.
- **Also what leads to it:** a plain `static` function, a macro such as `#define NEXT (counter + 1)`, and a `static` pointer that starts as `&counter`.
- **Fine:** everything else of the header, as `lib::h::Point`, enumerators and constants, ordinary, `extern` and `static inline` functions, and a variable that is `const` all through.
- **Fine too:** `module h = #include "counter.h";` in `main.clm`. Then `h::counter` is the one of `main`, and says so by its name. `lib::h::counter` is still an error.
- **C++ does the same.** A declaration there must not name an entity that is local to another translation unit ([\[basic.link\]](https://eel.is/c++draft/basic.link), paragraph 18). It has an exception for header units, which we don't take: it lets each file have a copy, as in the program above.
- **Not taken: leaving it as it is in C.** The program would silently read another variable.
- **Not taken: an error for the `#include` in the interface.** Then `lib` could not show a type of a header that happens to have a `static` variable.

#### C functions and `extern`

A function or variable of C's satisfies a declaration without `extern`, as OCaml's `external` satisfies a `val`. A declaration with `extern` needs one of C's.

```c
module type Output {
    int puts(const char* text);
}

module type COutput {
    extern int puts(const char* text);
}

module c {
    extern int puts(const char* text);
}

module silent {
    int puts(const char* text) { return 0; }
}

module a : Output = c;            // fine
module b : Output = silent;       // fine
module d : COutput = c;          // fine
module e : COutput = silent;     // error: `puts` is not `extern` in `silent`
```

A caller of `a::puts` need not care which language it is written in, so `Output` takes both. `COutput` promises more: that this is the C function called `puts`. `silent` breaks that promise.

A `.clmi` and its own `.clm` are stricter, and must both have `extern` or both not:

```c
// io.clmi
int puts(const char* text);
```
```c
// io.clm
extern int puts(const char* text);     // error: the interface declares it without `extern`
```

A user of `io` is compiled from `io.clmi` alone. It would call a function of the module `io`, which has another name in the generated C than C's `puts`, and the program would not link.

#### A functor or a type parameter

A functor is for a parameter that comes with operations. Code that is generic over a bare type uses a type parameter (see Generics).

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module pick(elem : Ord) {
    elem::Key min(elem::Key a, elem::Key b) { return elem::compare(a, b) < 0 ? a : b; }
}

void swap<T>(T* a, T* b) { T old = *a; *a = *b; *b = old; }
```

`min` needs to know how two keys are ordered, and every function of one set must agree on it, so the module fixes it once. `swap` needs nothing of `T`, so an argument like `int_ord` would only be more to write.

#### A functor can apply another one

```c
// int_ord.clm
type Key = int;

int compare(int a, int b) { return a - b; }
```
```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;

    bool holds(Cell* c, elem::Key k) {
        checks++;
        return elem::compare(c.key, k) == 0;
    }
}

module pair(elem : Ord) {
    module left = cell(elem);
    module right = cell(elem);
    type Pair = struct { left::Cell a; right::Cell b; };

    bool holds(Pair* p, elem::Key k) {
        return left::holds(&p.a, k) || right::holds(&p.b, k);
    }
}
```
```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module ints = coll::pair(int_ord);
module own = coll::cell(int_ord);

int main() {
    ints::Pair p = { { 5 }, { 6 } };
    own::Cell* a = &p.a; // fine: also the `Cell` of `cell(int_ord)`
    ints::holds(&p, 6);
    own::holds(a, 5);
    return ints::left::checks + ints::right::checks + own::checks - 3;
}
```

`ints` has two modules of its own, `ints::left` and `ints::right`, each with a `checks`. They are as separate as two applications in a file are, and so are those of a second `coll::pair(int_ord)`. The types are shared as always: in `ints`, `cell(elem)` is `cell(int_ord)`, so `ints::left::Cell` and `own::Cell` are one type. All of this is as in OCaml.

An argument there is a parameter, a module in one, a module from outside the functor, or one that the body makes, as below.

#### A body can give the modules that it makes to other functors

```c
// main.clm
module type Ord {
    type Key;

    int compare(Key* a, Key* b);
}

module reversed(elem : Ord) {
    type Key = elem::Key;

    int calls = 0;

    int compare(Key* a, Key* b) {
        calls++;
        return elem::compare(b, a);
    }
}

module sorted(elem : Ord) {
    type Set = struct { elem::Key*? smallest; };

    bool is_before(elem::Key* a, elem::Key* b) {
        return elem::compare(a, b) < 0;
    }
}

module map(elem : Ord) {
    module down = reversed(elem);
    module keys = sorted(down);
    type Entry = struct { keys::Set set; };
}

module ints {
    type Key = int;

    int compare(Key* a, Key* b) {
        return *a - *b;
    }
}

module a = map(ints);
module b = map(ints);

a::keys::Set set_of(b::Entry entry) {
    return entry.set;                           // fine: `b::keys::Set` is `a::keys::Set`
}

int main() {
    int one = 1;
    int two = 2;
    a::keys::is_before(&two, &one);             // counts in `a::down::calls`
    return a::down::calls + b::down::calls - 1;
}
```

`sorted(down)` applies `sorted` to a module that `map` makes. Any module of the body can be such an argument if it is defined above: one that a functor makes, one written in braces, one with a module type, a second name for a parameter, and a module in one of these. It is also one for a functor that the body declares.

The two rules for applications hold here too:

- **The types are one for the same arguments.** `a` and `b` are both `map(ints)`, so `a::keys::Set` and `b::keys::Set` are one type. With `module c = map(longs);`, `c::keys::Set` is another.
- **The variables are separate.** `a::down` and `b::down` have a `calls` each. `a::keys` calls the `compare` of `a::down`, and `b::keys` that of `b::down`.

The reason for the first is `Entry`. It is written in the body, so it is one type for `a` and `b`, as every other type there. If `a::keys::Set` and `b::keys::Set` were two types, its member `set` would have both.

OCaml does make them two. There, a type is named by the path to its argument, and `A.Down` and `B.Down` are two paths. Its `x.A.set` or `x.B.set` says which of the two a member is, and Clam has no such syntax.

It is the same where the argument is named from outside, as in `module s = sorted(a::down);`. Which modules are the same argument is one rule for the whole language: see "Modules that are made in the same way have the same types".

A module type can hide what the body knows. After `module down : Ord = reversed(elem);`, nothing says how large a `down::Key` is, so `sorted(down)` is an error. It is the same at the top level of a file. `module down : Ord<Key = elem::Key> = reversed(elem);` is accepted.

The alternatives:

- **Two types, as in OCaml.** `Entry` would then need a syntax for which of the two is meant.
- **An error.** This was the rule before. `map` had to take `down` as a second parameter, and whoever applied it made the module.

#### A functor in a functor uses the module that it is from

```c
// int_ord.clm
type Key = int;

int compare(int a, int b) { return a - b; }
```
```c
// main.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module outer(elem : Ord) {
    int count = 0;

    module inner(other : Ord) {
        type Pair = struct { elem::Key first; other::Key second; };

        int bump() { return ++count; }
    }

    module own = inner(elem);
}

module int_ord = #include "int_ord";
module a = outer(int_ord);
module b = outer(int_ord);
module p = a::inner(int_ord);
module q = b::inner(int_ord);

q::Pair same(p::Pair pair) { return pair; } // fine: one type

int main() {
    int first = a::own::bump(); // 1, in `a::count`
    int second = p::bump();     // 2, in `a::count` too
    int third = q::bump();      // 1, in `b::count`
    return first * 100 + second * 10 + third - 121;
}
```

`inner` sees what `outer` has, as any body sees what is around it. So there is an `inner` in each module that `outer` makes, and `a::inner` uses what is in `a`:

- `count` is a variable of `a`. Everything that `a::inner` makes shares it, and so does what the body of `outer` itself made with `inner`, as `a::own`. `b` has another one.
- `elem::Key` is the `int` that `outer` was applied to.

`a::inner` and `b::inner` make the same types, as `outer` has the same argument in both. With `module b = outer(long_ord);`, `p::Pair` and `q::Pair` would be two types:

```c
// long_ord.clm
type Key = long;

int compare(long a, long b) { return a < b ? -1 : a > b; }
```
```c
// other.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module outer(elem : Ord) {
    module inner(other : Ord) {
        type Pair = struct { elem::Key first; other::Key second; };
    }
}

module int_ord = #include "int_ord";
module long_ord = #include "long_ord";
module a = outer(int_ord);
module b = outer(long_ord);
module p = a::inner(int_ord);
module q = b::inner(int_ord);

q::Pair same(p::Pair pair) { return pair; }
```

```
error: mismatched types
    ┌─ other.clm:20:37
 20 │  q::Pair same(p::Pair pair) { return pair; }
    │                                      ^^^^ expected `other::outer(long_ord)::inner(int_ord)::Pair`, found `other::outer(int_ord)::inner(int_ord)::Pair`
```

All of this is as in OCaml, where the path of the type is `Outer(Int_ord).Inner(Int_ord).pair` for both `P` and `Q` of the first program. `outer::inner(int_ord)` is an error in both languages, as `outer` is no module.

If the module type of `outer` does not list `inner`, no module that `outer` makes has it. The body can use it all the same.

#### A parameter can have a functor

```c
// sigs.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type SetOf {
    type Key;
    type Set;
    Set* single(Key* key);
}

module type Collections { module sorted(elem : Ord) : SetOf<Key = elem::Key>; }
```
```c
// coll.clm
module sigs = #include "sigs";

module sorted(elem : sigs::Ord) {
    type Key = elem::Key;
    type Set = struct { Key*? only; };

    Set set = {};
    int made = 0;

    Set* single(Key* key) {
        set.only = key;
        made += 1;
        return &set;
    }
}
```
```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// main.clm
module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";

module index(c : sigs::Collections, elem : sigs::Ord) {
    module keys = c::sorted(elem);

    keys::Set* of(elem::Key* key) { return keys::single(key); }
}

module a = index(coll, int_ord);
module ints = coll::sorted(int_ord);

int main() {
    int three = 3;
    ints::Set* set = a::of(&three);
    return set.only == &three ? 0 : 1;
}
```

So `index` can be written for any library of collections, and whoever applies it says which one. The body knows what `Collections` says of `c::sorted`, as it knows only what `Ord` says of `elem`. With an `int count() { return keys::made; }` in the body:

```
error: cannot find `made` in module `keys`
    ┌─ main.clm:8:32
  8 │      int count() { return keys::made; }
    │                                 ^^^^ not found in `keys`
```

In `a`, `c::sorted` is `coll::sorted`. So `a::keys::Set` is the `Set` of `coll::sorted(int_ord)`, and `main` can use the result of `a::of` as an `ints::Set*`. The names stay those of `Collections`: `a::keys::made` is an error outside too. This is how a type of an argument works as well: `a` shows that `elem::Key` is an `int`. All of it is as in OCaml.

It is different from `module c : sigs::Collections = coll;`, whose `c::sorted` makes types of its own. There somebody asks for `c` to be sealed. An argument is only compared with its module type.

The argument must have a functor that matches the declared one, as in "A module type can declare a functor". `index(int_ord, int_ord)` is this error:

```
error: module does not have everything that its module type declares
    ┌─ main.clm:11:18
 11 │  module a = index(int_ord, int_ord);
    │                   ^^^^^^^ missing `sorted`
```

The body can also give the functor another name, `module sorted = c::sorted;`. Then `a::sorted(int_ord)` makes the types of `coll::sorted(int_ord)`, and has only the names that `Collections` says.

A type that the functor makes is abstract in the body if the module type does not say what it is, and it has no size there, as for every application whose module type has an abstract type. So the body uses it behind a pointer. With a `keys::Set own;` in `of`:

```
error: the size of `Set` is not known
    ┌─ main.clm:9:9
  9 │          keys::Set own;
    │          ^^^^^^^^^ abstract type
    = note: the module type of `c::sorted(elem)` does not say what it is
    = help: use it behind a pointer: `Set*`
```

An `elem::Key` can be held by value, as every argument has to give a type with a size for it. If the same were asked for `Set`, a library whose `.clmi` hides its `Set` could not be given to `index`. Holding a `Set` by value can be allowed later without breaking programs. The error is then at an application whose argument gives no size for it.

#### What a declared functor makes can have a functor

```c
// sigs.clm
module type Any { type Key; }

module type Stores {
    module store(elem : Any) : {
        void add(elem::Key* item);

        module view(other : Any) : {
            type Pair;
            Pair* join(other::Key* with);
            int size();
        };
    };
}
```
```c
// last.clm
module sigs = #include "sigs";

module store(e : sigs::Any) {
    e::Key*? item = nullptr;
    int count = 0;

    void add(e::Key* added) {
        item = added;
        count += 1;
    }

    module view(o : sigs::Any) {
        type Pair = struct { e::Key*? item; o::Key*? with; };
        Pair pair = {};

        Pair* join(o::Key* with) {
            pair.item = item;
            pair.with = with;
            return &pair;
        }

        int size() { return count; }
    }
}
```
```c
// int_key.clm
type Key = int;
```
```c
// long_key.clm
type Key = long;
```
```c
// main.clm
module sigs = #include "sigs";
module last = #include "last";
module int_key = #include "int_key";
module long_key = #include "long_key";

module report(s : sigs::Stores, elem : sigs::Any) {
    module items = s::store(elem);
    module names = items::view(int_key);

    names::Pair* of(elem::Key* item, int* name) {
        items::add(item);
        return names::join(name);
    }
}

module a = report(last, long_key);
module again = a::items::view(int_key);
module direct = last::store(long_key);
module pairs = direct::view(int_key);

int main() {
    long item = 5;
    int name = 1;
    pairs::Pair* pair = a::of(&item, &name);
    a::items::add(&item);
    int same = again::size(); // 2, in the `count` of `a::items`
    int other = pairs::size(); // 0, in the `count` of `direct`
    return pair.item == &item && same == 2 && other == 0 ? 0 : 1;
}
```

`report` works with any library of stores, and it can use a `view` of a store that it made itself. `Stores` says so once, for both functors: `other` and `Pair` belong to the inner one, and `elem` is that of the functor around it.

Everything that holds for a functor which a module type declares holds for the inner one too, at any depth. It is as in OCaml:

- In `report`, only what `Stores` says of `view` is known. In `a`, the types are those of `last`: `names::Pair` is the `Pair` of `last::store(long_key)::view(int_key)`, and so `main` can use it as a `pairs::Pair`.
- `a::items::view` uses the variables of `a::items`, as in "A functor in a functor uses the module that it is from". `again` counts what `a::items` got, and `pairs` what `direct` got.
- The body can give the inner functor another name, `module look = items::view;`. Then `a::look(int_key)` is the same as `a::items::view(int_key)`.

The names stay those of `Stores` at each depth. With `int count() { return a::items::count; }` at the end of `main.clm`:

```
error: cannot find `count` in module `items`
    ┌─ main.clm:31:32
 31 │  int count() { return a::items::count; }
    │                                 ^^^^^ not found in `items`
```

A module with the module type `Stores` has functors of its own, and so has what they make. With these lines at the end of `main.clm`, `others` and `pairs` have two types:

```c
module c : sigs::Stores = last;
module sealed = c::store(long_key);
module others = sealed::view(int_key);

others::Pair* same(pairs::Pair* pair) { return pair; }
```
```
error: mismatched types
    ┌─ main.clm:35:48
 35 │  others::Pair* same(pairs::Pair* pair) { return pair; }
    │                                                 ^^^^ expected `main::c::store(long_key)::view(int_key)::Pair*`, found `last::store(long_key)::view(int_key)::Pair*`
```

`last` can ask for less than `Stores` says and have more, for each of the two functors. If its `view` has no `size`, the error says where it is missing:

```
error: module does not have everything that its module type declares
    ┌─ main.clm:16:19
 16 │  module a = report(last, long_key);
    │                    ^^^^ missing `store::view::size`
```

A `.clmi` can declare such functors too. There the `.clm` defines the outer one, and what that makes has to have the inner one.

#### A functor is not applied in its own body

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module nest(elem : Ord) {
    module deeper {
        type Key = elem::Key*;
        int compare(Key a, Key b) { return elem::compare(*a, *b); }
    }
    module inner = nest(deeper);       // error: `nest` is applied in its own body
}
```

Each application is compiled separately. Applying `nest` to a module whose `Key` is `int` would need one for `int*`, that one for `int**`, and so on without end. OCaml needs no such rule, as `nest` is not in scope in its own body there, and `nest(deeper)` is an unknown name. A module in Clam sees only the modules above it too, but the compiler says what is really wrong.

Two functors that apply each other are the same mistake. In one file the first can't name the second, as that is further down. In two files each sees the interface of the other:

```c
// sigs.clm
module type Any { type Key; }
```
```c
// one.clmi
module sigs = #include "sigs";

module f(elem : sigs::Any) : sigs::Any<Key = elem::Key>;
```
```c
// one.clm
module two = #include "two";

module f(elem : sigs::Any) {
    module inside = two::g(elem);
    type Key = inside::Key;
}
```
```c
// two.clmi
module sigs = #include "sigs";

module g(elem : sigs::Any) : sigs::Any<Key = elem::Key>;
```
```c
// two.clm
module one = #include "one";

module g(elem : sigs::Any) {
    module inside = one::f(elem);
    type Key = inside::Key;
}
```

```
error: functor `f` is applied in its own body
    ┌─ one.clm:4:21
  4 │      module inside = two::g(elem);
    │                      ^^^^^^^^^^^^ this leads back to `one::f`
    = note: `two::g` applies `one::f`
    = note: a functor cannot be applied in its own body, also not through others
```

Only `two.clm` says that `g` applies `f`, and not `two.clmi`. So a change to a body in one file can give another file this error. That can't be avoided: to put it into the interface, a `.clmi` would have to list what each body applies. A module that a `.clmi` declares has the same exception, if it is defined as itself. OCaml has no such case, as its files can't depend on each other in a circle.

It is an error also if nothing applies `f`, as it could never be applied.

The body of a functor in a functor is a part of both bodies, so it can apply neither:

```c
module type Any { type Key; }

module outer(elem : Any) {
    module inner(other : Any) {
        module x = inner(other); // error: `inner` is applied in its own body
        module y = outer(other); // error: `outer` is applied in its own body
    }
}
```

Applying `outer` there can come to an end, as making `outer` makes nothing for `inner`. This would, if it were accepted:

```c
module type Any { type Key; }

module tree(elem : Any) {
    type Tree = struct { elem::Key*? root; int size; };

    module map_to(other : Any) {
        module target = tree(other);

        void map(Tree* from, target::Tree* into) {
            into.size = from.size;
        }
    }
}
```

```
error: functor `tree` is applied in its own body
    ┌─ main.clm:7:25
  7 │          module target = tree(other);
    │                          ^^^^ this is in the body of `tree`
    = note: a functor cannot be applied in its own body, also not in the body of a functor inside it, as `map_to` is
    = help: declare a functor outside `tree` that takes the arguments of both
```

It is rejected as in OCaml, where `tree` is not in scope in its own body. The alternative is to accept it if each application needs only a finite number of others, which is known only once all bodies are read. Nothing is lost, as a functor `map_to(elem : Any, other : Any)` below `tree` can apply it to both.

#### Each application has its own variables, and shares its types

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;
    bool holds(Cell* c, elem::Key k) { checks++; return elem::compare(c.key, k) == 0; }
}
```
```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";

module a = coll::cell(int_ord);
module b = coll::cell(int_ord);
module c = a;                                  // an alias: `c` is `a`

int main() {
    a::Cell x = { 5 };
    c::holds(&x, 5);                           // counts in `a::checks`
    b::holds(&x, 5);                           // fine, and counts in `b::checks`
    return a::checks + b::checks - 2;
}
```

Each application is a module of its own. `a` and `b` each have a `checks` and a `holds`, as if the body were written out twice, so using one does not change the other. To share the variables, share the module: `c` is an alias, or one file has the application and others include that file.

But `a::Cell` and `b::Cell` are one type, as the functor and its argument are the same. This is what makes OCaml's functors applicative, and the variables are separate there too. Suppose two libraries each apply `cell` to `int_ord`. Neither knows of the other, and a `Cell` from one can still be given to the other.

The alternatives:

- **One module for the same arguments.** `a::checks` and `b::checks` would be one variable. Two modules that know nothing of each other would then change each other's state.
- **Other types too.** `b::holds(&x, 5)` would be an error. That is the simplest rule, but the two libraries above could not exchange a `Cell` unless they agreed on a third file to apply the functor in.

Sometimes the types should differ, as when a functor hands out numbers that index its own table. OCaml has generative functors for this: `module Fresh (X : S) () = struct ... end`, applied as `Fresh (E) ()`, gives new types each time. Clam does not have them yet, and `module fresh(p : S)() { ... }` is a syntax error. They can be added later without changing what the other functors do.

#### Modules that are made in the same way have the same types

Two modules have the same types if they are the same functor applied to the same arguments. Their names do not count, and neither does where the application is written.

```c
// main.clm
module type Ord {
    type Key;

    int compare(Key* a, Key* b);
}

module reversed(elem : Ord) {
    type Key = elem::Key;

    int calls = 0;

    int compare(Key* a, Key* b) {
        calls++;
        return elem::compare(b, a);
    }
}

module sorted(elem : Ord) {
    type Set = struct {
        elem::Key*? smallest;
    };

    bool is_before(elem::Key* a, elem::Key* b) {
        return elem::compare(a, b) < 0;
    }
}

module map(elem : Ord) {
    module down = reversed(elem);
    module keys = sorted(down);
}

module ints {
    type Key = int;

    int compare(Key* a, Key* b) {
        return *a - *b;
    }
}

module d = reversed(ints);
module e = reversed(ints); // made as `d` is
module a = map(ints);

module by_d = sorted(d);
module by_e = sorted(e);

by_d::Set names(by_e::Set set) {
    return set; // fine: both are `sorted(reversed(ints))::Set`
}

by_d::Set places(a::keys::Set set) {
    return set; // fine: `a::down` is `reversed(ints)` too
}

int main() {
    int one = 1;
    int two = 2;
    by_d::is_before(&two, &one); // counts in `d::calls`
    return d::calls * 10 + e::calls - 10; // `e::calls` is another variable
}
```

An argument is compared in the same way, so the rule is all there is to know about a module that a functor makes. A module that no functor makes is what it is by where it is written:

| Modules | Same types? |
|---|---|
| `module d = reversed(ints);` and `module e = reversed(ints);` | yes: the same functor and argument |
| `sorted(d)` and `sorted(e)` | yes: `d` and `e` are made in the same way |
| `d`, and `down` in `map(ints)` | yes: both are `reversed(ints)` |
| the same application in two files | yes |
| `module other = d;`, or `d` after a *using-declaration* | yes: another name for `d` |
| `reversed(ints)` and `reversed(longs)` | no: two arguments |
| `module one { ... }` and `module two { ... }` with the same text | no: each is a module of its own |
| a module in braces in the body of `map`, in two `map(ints)` | yes: one place, and the same application |
| `module s : Ord<Key = int> = d;` and `d` | no: a module type makes new types |
| `module s : Ord<Key = int> = d;` and `module t : Ord<Key = int> = d;` | no: each makes its own |
| `a::down`, and `sealed::down` after `module sealed : Has = a;` | no: what is in `sealed` is as new as `sealed` |

Only types are shared. Each application has its own variables, and each function uses those of its own module.

**To keep two apart, give one a module type.** What it hides can't be seen through it, so nobody can tell how it was made:

```c
// main.clm
module type Ord {
    type Key;

    int compare(Key* a, Key* b);
}

module by_sign(elem : Ord) {
    type Key = elem::Key;

    int sign = 1; // each application has its own, so `up` and `down` can differ

    int compare(Key* a, Key* b) {
        return sign * elem::compare(a, b);
    }
}

module sorted(elem : Ord) {
    type Set = struct {
        elem::Key*? smallest;
    };
}

module ints {
    type Key = int;

    int compare(Key* a, Key* b) {
        return *a - *b;
    }
}

module up = by_sign(ints);
module down = by_sign(ints);
module hidden : Ord<Key = int> = down;

module of_up = sorted(up);
module of_down = sorted(down);
module of_hidden = sorted(hidden);

of_up::Set mixed(of_down::Set set) {
    return set; // accepted, and wrong after `down::sign = -1;`
}

of_up::Set kept_apart(of_hidden::Set set) {
    return set; // error: `of_hidden::Set` is not `of_up::Set`
}

int main() {
    down::sign = -1;
    return 0;
}
```

`mixed` is what the rule costs: two sets of one type can be ordered in two ways if `compare` depends on a variable of its module, and the compiler does not say so. A type that is written in the body of `by_sign` itself has the same problem.

Why this rule, and not OCaml's: inside a functor, Clam can't follow OCaml, and a rule only for that place would be a second one.

```c
// main.clm
module type Any { type Key; }

module reversed(elem : Any) {
    type Key = elem::Key;
}

module sorted(elem : Any) {
    type Set = struct { elem::Key*? smallest; };
}

module map(elem : Any) {
    module down = reversed(elem);
    module keys = sorted(down);

    type Entry = struct { keys::Set set; };
}

module ints {
    type Key = int;
}

module a = map(ints);
module b = map(ints);

a::keys::Set first(b::Entry entry) {
    a::Entry same = entry; // fine: `a::Entry` and `b::Entry` are one type
    return same.set; // so this is an `a::keys::Set` and a `b::keys::Set`
}

int main() { return 0; }
```

`Entry` is written in the body of `map`, so it is one type for every `map(ints)`, in OCaml too. Then `set` has one type in Clam, whichever application it is named through, and `a::keys::Set` has to be `b::keys::Set`. OCaml makes them two types, and its programs say which one they mean: `entry.A.set` or `entry.B.set`. Clam has no such syntax.

So names could not count for the modules that a functor makes. At the top of a file they did at first, as in OCaml, and that was two rules:

| | Did names count? |
|---|---|
| `a::down` and `b::down`, made in the body of `map` | no |
| `module d = reversed(ints);` and `module e = reversed(ints);` | yes |

- **One rule is easier to work with.** To know whether `sorted(d)` and `sorted(e)` had the same types, one had to know where `d` and `e` were made. Now it is enough to know how.
- **A name is not a promise.** OCaml can write `Sorted(Reversed(Ints))`, and a name there can mean "keep this apart". In Clam every application has to have a name ("An application is given a name"), also if nobody means anything by it. Two libraries that each write `module down = reversed(int_ord);` can exchange a `sorted(down)::Set`.
- **It is what C++ does**, where `sorted<reversed<ints>>` is one type wherever it is written.

The cost is `mixed` above, which OCaml would reject. To go back to OCaml's rule later would break programs, and to go from that rule to this one would not.

OCaml goes by the path to the argument. It agrees on most of the table, and differs where two names are made in the same way:

| | OCaml | Clam |
|---|---|---|
| `Sorted(Reversed(Ints))`, written out twice | one type | one type, with a name for each `reversed(ints)` |
| `Sorted(D)` and `Sorted(E)` | two types | one type |
| `Sorted(D)` and `Sorted(Reversed(Ints))` | two types | one type |
| `Sorted(A.Down)` and `Sorted(B.Down)`, where `A` and `B` are `Map(Ints)` | two types | one type |
| `D` and `module Hidden : ORD = D` | two types | two types |

Not taken:

- **OCaml's rule.** Two applications of `map` have one type for what is written in the body, and its members can't be two types at once (see "A body can give the modules that it makes to other functors"). So it would still be a second rule, for the bodies of functors.
- **New types for each application.** It is the simplest to say, but two libraries that each apply `cell` to `int_ord` could not exchange a `Cell`.
- **To compare what is in two modules.** Two modules in braces would be the same until one of them gets another line.

#### A second name for a parameter is not an alias

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
int secret() { return 7; }
```
```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted(elem : Ord) {
    module order = elem;
    bool before(order::Key a, elem::Key b) {       // fine, they are one type
        return order::compare(a, b) < 0;
    }
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
}
```
```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";

module a = coll::sorted(int_ord);
module x = coll::cell(int_ord);
module y = coll::cell(a::order);

int fine() { return a::order::compare(1, 2); }    // calls `int_ord::compare`
int wrong() { return a::order::secret(); }        // error: cannot find `secret` in module `order`

x::Cell* same(y::Cell* c) { return c; }            // error: mismatched types

int main() { return 0; }
```

Every module has a module type: the one that it is given, or else all that it declares. That of `int_ord` has `secret`. That of `elem` is `Ord`, and so is that of `order`, which is another name for it.

The application `a` says which module `elem` is. It does not change the module type:

| | In the body | In `a` |
|---|---|---|
| the module | `elem`, not known | `int_ord` |
| its module type | `Ord` | `Ord<Key = int>` |

So `a::order::Key` is `int`, a variable of `a::order` is the one of `int_ord`, and `a::order::secret` is an error. The body is checked with what `Ord` says, and so are its users.

`module order = shape;` is an alias, as everywhere. There the module is known, and its module type is all of it.

The argument of `y` is `a::order`, which is not the module `int_ord`. So `y::Cell` is not `x::Cell`, as for any two arguments.

- The same holds for a module in a parameter, as in `module order = elem::inner;`.
- A name for `order` is an alias, as `order` is a module of the body.
- Opening both with `using module elem; using module order;` is fine, as for a module and its alias: `compare` is one function in both.

A module that the parameter binds with `=` is known, and a name for it is an alias:

```c
// x.clm
type Key = int;

int secret() { return 7; }
```
```c
// h.clm
module order = #include "x";

module type In { module o = order; }
```
```c
// n.clm
module o = #include "x";
```
```c
// main.clm
module type Any { type Key; }

module type Holds {
    module order : Any;

    module type In { module o = order; }
}

module pair(e : Holds, b : e::In) {
    module bound = b::o;           // an alias of `e::order`
    module declared = e::order;    // a module of its own
}

module h = #include "h";
module n = #include "n";
module p = pair(h, n);

int fine() { return p::bound::secret(); }

int wrong() { return p::declared::secret(); }    // error: cannot find `secret` in module `declared`

int main() { return 0; }
```

`e::order` and `b::o` are the same module. But `Holds` declares `order`, and says only that it has a `Key`. `In` says which module `o` is, and so `b::o` is all of that one: `x`, once `pair` is applied.

It does not matter how the module is reached. `module declared = order;` after `using module e;` or `using e::order;` is a module of its own, and `module bound = o;` after `using module b;` is an alias.

This is OCaml's rule. For a functor argument `E`, `module Order = E` makes a module with the signature and the types of `E`, and `A.Order.secret` is an unbound value. The alternative was to keep the alias and report it as an error, so that one has to write `module order : Ord<Key = elem::Key> = elem;`. That says the same with more to write, and has to list every type.

#### A module type has no alias of a parameter

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted(elem : Ord) {
    module type Ordered {
        module order = elem;                       // error: cannot alias a functor parameter in a module type
    }
}

module map(elem : Ord, table : { module order = elem; }) {}    // error: the same
```

In a module type, `module order = shape;` says that `order` has to be the very module `shape`. For a parameter, that would be the argument, and the body knows only what `Ord` says of it. It can't be a new module either, as in a body: then nothing that exists could be it. So one writes what `order` has to have, with the types of the parameter:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted(elem : Ord) {
    module type Ordered {
        module order : Ord<Key = elem::Key>;       // fine
    }
}

module map(elem : Ord, table : { module order : Ord<Key = elem::Key>; }) {
    int compare(elem::Key a, elem::Key b) {
        return table::order::compare(a, b);        // takes an `elem::Key`
    }
}
```

`order` can then be any module with that `Key`, and not only the argument. The compiler suggests this form.

- The same holds for a module in a parameter, as in `module order = elem::inner;`.
- After `module second = elem;` in the body, a module type in the body can have `module order = second;`. `second` is a module of the body, and known there. So can `module order = second::inner;`.
- Here the start of the path decides. `module o = b::o;` is an error for a parameter `b` also if its module type says which module `o` is, and `module o = k::o;` is fine after `module k : e::In = b;`. A `using` does not hide where a name is from: after `using module b;`, `module inner = o;` is an error, and after `using module k;` it is fine.

OCaml rejects and accepts the same: "Functor arguments ..., such as E, cannot be aliased". The alternative was to accept the alias, so that `table` must have the very module that is given for `elem`. That can be useful, but what `map` can use of `order` would still be only what `Ord` says.

#### In a parameter, an alias in the module type is a module of its own

```c
// x.clm
type Key = int;

int rank(Key key) { return key; }
```
```c
// y.clm
type Key = int;

int rank(Key key) { return key + 1; }
```
```c
// h.clm
module order = #include "x";
module again = #include "y";
```
```c
// main.clm
module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
    module again = order;
}

module use(e : Holds) {
    int difference(e::order::Key key) {
        return e::again::rank(key) - e::order::rank(key);
    }
}

module h = #include "h";
module u = use(h);

int main() { return u::difference(3) - 1; }    // calls the `rank` of `y` and that of `x`
```

`Holds` says that `again` is `order`. For a parameter, that is only so for the types:

| | In the body | In `u` |
|---|---|---|
| `e::again::Key` | `e::order::Key` | `int` |
| `e::again::rank` | another function than `e::order::rank` | the one of `y` |

So the body can give an `e::order::Key` to `e::again::rank`. An argument whose `again` has another `Key` than its `order` is an error: `` `again::Key` does not have the type that the module type gives it``. A struct in `Any` must be the same struct in both.

As one module can't have two functions `rank`, `e::order` and `e::again` are two modules, also if the argument has one module for both:

```c
// x.clm
type Key = int;

int rank(Key key) { return key; }
```
```c
// h.clm
module order = #include "x";
module again = order;
```
```c
// main.clm
module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
    module again = order;
}

module cell(e : Any) {
    type Cell = struct { e::Key key; };
}

module nested(e : Holds) {
    module whole = e;
    module second : Holds = e;    // error: module `again` is not the one in the module type
}

module h = #include "h";
module n = nested(h);
module p = cell(n::whole::order);
module q = cell(n::whole::again);

q::Cell* same(p::Cell* cell) { return cell; }    // error: mismatched types

int main() { return 0; }
```

- It is so at any depth, and for an alias of an alias. In `module type In { module o = again; }` inside `Holds`, `o` is `e::again` for a parameter `b : e::In`.
- An alias of a module from outside of the parameter stays an alias, and the argument must have that very module: `module order = shape;`, or the `o = order` of an `e::In`, where `e` is a parameter before it.
- Only the path of the alias decides. After `module order = shape;`, a `module again = order;` is a module of its own, and so is a `module deep = order::deep;`. The argument can have another module for `again`, if that has all that `shape` has, with the types of `shape`. With `module again = shape;` it must be `shape`.
- It is so only for parameters. In `module s : Holds = h;`, and in what a functor with the module type `Holds` makes, `again` is `order`. So the `h` of the first program is no `Holds` there.
- To give `e` a module type in the body, write one that does not say that the two are the same, as `module type Both { module order : Any; module again : Any; }`.

This is OCaml's rule: the signature of a functor's parameter has no aliases of what is in it, and `Again` becomes `sig type key = Order.key ... end`. The alternative was to ask the argument for one module, so that `e::again` is `e::order` in the body too. Then `use(h)` is an error, and the second program is not. It was not taken, as a module that fits a functor in OCaml should fit it here.

#### An argument is defined above the application

```c
// lib.clmi
module coll = #include "coll";
module s : coll::Ord;
```
```c
// lib.clm
module users = #include "users";
module int_ord = #include "int_ord";
module a = coll::cell(users::lib::s);    // error: `s` is used before it is defined
module s = int_ord;
module b = coll::cell(users::lib::s);    // fine

int main() { return 0; }
```
```c
// coll.clm
module type Ord { type Key = int; }

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
}
```
```c
// int_ord.clm
type Key = int;
```
```c
// users.clm
module lib = #include "lib";
```

`users::lib::s` is the `s` that this file defines further down. At `a` it is not known yet which module that is, so it is not known which types `a` has. `cell(s)` in the same place is the same error.

OCaml rejects this too, for any path. The alternative was to read the file again with what is found further down. Then a program would be valid that is an error when it says `s` directly.

#### An application is given a name

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module pick(elem : Ord) {
    type Pair = struct { elem::Key a; elem::Key b; };
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module int_pick = pick(int_ord);
int_pick::Pair pair;                   // fine
```

An application must be bound to a name, and its arguments are names of modules. So one can't be an argument or a part of a path:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module reversed(elem : Ord) {
    type Key = elem::Key;
    int compare(Key a, Key b) { return elem::compare(b, a); }
}

module sorted(elem : Ord) {
    type List = struct { elem::Key[] items; };
}

module down = reversed(int_ord);
module list = sorted(down);                     // fine

module other = sorted(reversed(int_ord));       // error: a functor application cannot be used as an argument
reversed(int_ord)::Key key;                     // error: a functor application cannot be used in a path
```

- Each application has variables and functions of its own. The name shows where they are, and how many there are. It is also what a debugger and the C can call them by.
- In `reversed(int_ord)::Key key;`, what looks like a call would be the start of a type.
- Every program can still be written, with one more line for each application.

The alternative was OCaml's, which allows `Sorted(Reversed(Int_ord))`. Then an application with no name would need one that the compiler makes up, and would have variables that nothing else can use. It can be allowed later, as no program that is valid now would change.

#### An interface does not apply a functor

An application makes variables and functions, so it is in a `.clm`. A `.clmi` or a module type declares the module by its module type.

```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Key;
    type Cell;
    bool holds(Cell* c, Key k);
}

module cell(elem : Ord) {
    type Key = elem::Key;
    type Cell = struct { Key key; };
    bool holds(Cell* c, Key k) { return elem::compare(c.key, k) == 0; }
}
```
```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```
```c
// lib.clmi
module coll = #include "coll";
module int_ord = #include "int_ord";

module a : coll::CellOf<Key = int>;     // fine
module b = coll::cell(int_ord);         // error: functor application in an interface
```
```c
// lib.clm
module a = coll::cell(int_ord);
```

This is OCaml's rule: a signature can have `module A : S`, and `module A = F (X)` there is a syntax error. The alternative was to allow it, so that `b::Cell` is known to be the `Cell` of `cell(int_ord)`. Then each module that has a module type with an application in it would need variables of its own for that, which nothing in the module type shows.

#### Aliases and files

A module or a module type can be given another name. Like `type`, this is only an alias.

```c
// net/tcp.clm
int connect(int port) { return port; }
```
```c
// net.clm
module tcp = #include "net/tcp";
```
```c
// main.clm
module net = #include "net";
module tcp = net::tcp;           // `tcp::connect` and `net::tcp::connect` are one function

module type IntStack { void push(int x); }
module type Stack = IntStack;   // `Stack` and `IntStack` are one module type

int main() { return tcp::connect(80) - net::tcp::connect(80); }
```

A file is always a plain module, never a functor. A functor is declared inside one, as OCaml's `Set.Make` is, and applied by its path, as `coll::max(int_ord)` is above. So `#include "coll"` always gives a module that can be used at once, and a file needs no header to say what its parameters are.

### Methods

`x.f(a)` is sugar for `m::f(x, a)`, where `m` is the module that defines the type of `x`. There is no other dispatch and no separate method namespace.

If the function takes a pointer and `x` is a value, its address is taken automatically, as in Go: `s.push(1)` is `array_stack::push(&s, 1)`. `x` must be addressable.

If `x` is already a pointer it is passed as it is, and extra pointer levels are dereferenced. The module is the one where the type's body is written, whatever name the type is used under, so an alias in another module adds no methods. For a type from a functor this does not say which application is meant, as several can share the type. That is not decided yet. Built-in arithmetic types have no methods.

A member is found first: if `x` has a member `f`, `x.f(a)` calls the member, as in C, and the module function is written `m::f(x, a)`.

Unlike Go, a pointer is never dereferenced into a by-value parameter, because that copies the value silently: with `Vec* x` and `len(Vec v)`, `x.len()` is an error and is written `(*x).len()`.

### Files and includes

A file `tcp.clm` is a module. Its contents are the module body, with no `module` wrapper. `tcp.clmi`, if present, is its signature: its contents are implicitly a module type, as with OCaml's `.mli`. Without one, the whole file is the interface.

Unlike an `.mli`, the interface is part of the module, so nothing is defined twice. A type defined in `tcp.clmi` is in scope in `tcp.clm` and is not repeated there. `tcp.clm` supplies what the interface leaves open: the definition of each abstract type and the body of each function, plus anything private. This gets what C gets from a `.c` including its own `.h`, but checked. The interface must stand alone: it cannot use names that only `tcp.clm` declares.

An interface can also hold constants (`constexpr int MAX_CONN = 64;`), variables (`int verbosity;`, defined in the `.clm`) and module bindings (`module tcp = #include "net/tcp";`, which is how a module with an interface exposes `net::tcp`). The rule is the same throughout: what the interface defines in full is not repeated, and what it only declares is completed in the `.clm`.

```c
// shape.clmi
type Point = struct { int x; int y; };
type Cache;
Cache* cache();
int sum(Cache* c, Point* p);
```
```c
// shape.clm
type Cache = struct { int last; };         // the interface leaves it open
Cache only = {};
Cache* cache() { return &only; }

int sum(Cache* c, Point* p) {              // `Point` is from `shape.clmi`
    c.last = p.x + p.y;
    return c.last;
}
```
```c
// main.clm
module shape = #include "shape";

int main() {
    shape::Point p = { 1, 2 };
    return shape::sum(shape::cache(), &p) - 3;
}
```

Writing `type Point = struct { int x; int y; };` in `shape.clm` too is an error: `` `Point` is already defined by the module's interface ``.

This is the rule for every signature (see "What a module inherits from its signature"): `shape.clm` inherits `Point`, which `shape.clmi` defines, and defines `Cache`, which it leaves open. In OCaml an `.ml` repeats the types of its `.mli`.

An interface can also say only which signature a module has, and leave open which module it is. The `.clm` then defines it, and there it is just what it is defined as:

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point p) { return p.x + p.y; }
int largest(Point p) { return p.x > p.y ? p.x : p.y; }
```
```c
// lib.clmi
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point p);
}
module s : Shape;
int total(s::Point* p);
```
```c
// lib.clm
module shape = #include "shape";
module s = shape;

int total(shape::Point* p) {               // the `s::Point*` of `lib.clmi`
    return s::sum(*p) + s::largest(*p);    // `Shape` has no `largest`, and `shape` has
}
```
```c
// main.clm
module lib = #include "lib";
module shape = #include "shape";

int main() {
    lib::s::Point p = { 1, 2 };
    shape::Point q = { 1, 2 };
    lib::total(&q);                        // error: expected `lib::s::Point*`, found `shape::Point*`
    return lib::total(&p) - 5;
}
```

`module s = shape;` is an alias, as it is anywhere else. What `lib.clmi` hides, it hides from the users of `lib`, and `lib.clm` is not one: it knows which module `s` is, just as it knows what an abstract type of its interface is. OCaml does the same, as an `.ml` does not see its `.mli`.

- To have `s` closed in `lib.clm` as well, write `module s : Shape = shape;` there.
- `s` cannot be used above its definition in another alias, a module type or a `using`, as is the rule for every module. So `module s = s;` is an error: `s` is not there yet.
- The alternative was that `s` has the types of `Shape` in `lib.clm` too. `lib.clm` could then not give a `shape::Point` to a function that takes an `s::Point`, though it says itself that they are the same.

A module in another file is brought in with `#include`, named without an extension:

```c
// tcp.clm
int connect(int port) { return port; }
```
```c
// main.clm
module tcp = #include "tcp";

int main() { return tcp::connect(80) - 80; }
```

- The name resolves to `tcp.clmi` if it exists, otherwise `tcp.clm`. Writing either extension is an error. A name with an extension, such as `"<stdio.h>"`, is a C header.
- The search is C's: a plain name is looked up relative to the including file, and may start with `./`; a name in angle brackets, `"<std/io>"`, in the `-I` directories and then in the standard library. See "Where a name in angle brackets is found".
- A module is identified by its resolved file. Including it from several places gives the same module, with the same types, and it is compiled once.
- There is no global module tree and no other way to refer to a module in another file. Directories do not nest by themselves: `net.clm` containing `module tcp = #include "net/tcp";` is what makes `net::tcp` exist.
- Module paths are written with `::`. `.` is only for members and method calls, so a local variable never hides a module. Module names are lower case.
- Modules and module types each have their own name space, as in OCaml, so a module `string` and a variable `string` can coexist. Types still share a name space with functions and variables. There is no real choice: C does the same for typedef names, so imported headers rely on it, and it is what makes `sizeof(x)`, `typeof(x)` and a macro argument unambiguous when the operand can be either a type or an expression.
- Includes cannot form a cycle, where a module with a `.clmi` is only its `.clmi`. See "Which includes are a cycle".
- A functor's body must be available wherever it is applied, so a library that exports a functor ships its source or a compiled form of it, not only a `.clmi`.

#### Which includes are a cycle

An include reads the `.clmi` of a module, or its `.clm` if it has none. Only what is read this way can form a cycle. So a `.clm` can use a module whose interface uses its own:

```c
// lib.clmi
type Point = struct { int x; };
type Log;
int total(Point p, Log* log);
```
```c
// a.clmi
module lib = #include "lib";
int use(lib::Point p, lib::Log* log);
```
```c
// lib.clm
module a = #include "a";
type Log = struct { int lines; };

int total(Point p, Log* log) {
    return a::use(p, log);
}
```

`a.clmi` needs `lib.clmi`, which needs nothing. In `lib.clm`, `lib::Log` is the `Log` that it defines, also in what `a` declares.

If `lib.clmi` included `a` as well, neither could be read first, and that is an error. So it is if `lib` has no `.clmi`, as then `lib.clm` is what `a.clmi` includes. Without the `lib.clmi` above, the first error is:

```
error: cycle detected when including a module
  1 │  module a = #include "a";
    │             ^^^^^^^^^^^^ part of the cycle
    = note: lib includes a includes lib
```

Interfaces that must not depend on each other in a circle are OCaml's rule, and in C two files can include each other's headers. OCaml does not accept the call above, though: when it compiles `lib.ml`, a type that `lib.ml` declares is not the one of `lib.mli`. Here they are one type, as they are everywhere else. OCaml also does not let the modules of one program need each other in a circle, as each one runs code when it starts. A module of Clam does not, so there is no order to find.

A module cannot include itself, as in OCaml. It has all of its names already.

The alternative was that every circle of includes is an error. Then `Point` would have to move to a third file.

#### The C has the type behind an abstract one

`lib.clmi` hides what `Total` is, and `main` can pass a pointer to one on:

```c
// lib.clmi
type Total;                                // hidden from whoever includes `lib`
Total* start();
int next(Total* t);
```
```c
// lib.clm
type Total = int;                          // what it is
Total kept = 1;

Total* start() {
    return &kept;
}

int next(Total* t) {
    return ++*t;
}
```
```c
// main.clm
module lib = #include "lib";

int main() {
    int(lib::Total*)* call = &lib::next;   // for `main`, a `Total` is only a name
    return call(lib::start()) - 2;         // an `int(int*)` is called as one
}
```

`main` is checked against `lib.clmi` alone. No message says that a `Total` is an `int`, and `main` can't use it as one. Only then does the compiler read the declarations of `lib.clm`, to write the C. There `next` takes an `int*` in every file:

```c
extern int clam_lib_e8acc63b_next(int*);   // the C of `main`; that of `lib` has the same type
```

- The reason is that C has no other way to call a function. A function is called with the type that it is defined with, or the call is undefined behaviour (C23 6.5.3.3). The same goes for a variable: all files must declare it with one type (6.2.7).
- The cost is that `main` can't be turned into C without `lib.clm`. If the file is not there, that is an error. It can still be checked without what is in the functions of `lib.clm`.
- `clamc` compiles `main` again when `lib.clm` changes. If the C comes out the same, as when a hidden struct gets a member, `clang` does not run.
- A file that uses no function, variable or struct with such a type does not read `lib.clm`.
- `clamc -fsyntax-only main.clm` makes no C and needs no `lib.clm`. If that is missing or has errors, `main` is still checked, against `lib.clmi`.

So two files can't hide types that are pointers to each other, as C has no type for that:

```c
// a.clmi
type A;                                    // `b` sees only that there is an `A`
```
```c
// a.clm
module b = #include "b";
type A = b::B*?;                           // error: what is `A` in C? a `B*`, so an `A**`, and so on
A kept = nullptr;                          // the first use of it that has to be written in C
```
```c
// b.clmi
type B;
```
```c
// b.clm
module a = #include "a";
type B = a::A*?;                           // the other half of the circle
```

```
error: type is defined as itself
    ┌─ a.clm:3:10
  3 │  type A = b::B*?;                           // error: what is `A` in C? a `B*`, so an `A**`, and so on
    │           ^^^^^^ refers to the type being defined
    = note: `b.clm` defines `B` as `a::A*?`
```

- `type A = A*;` in one file is the same error, and so it is in OCaml. Here no file can see it from the interfaces alone, so it is found once the `.clm` files are read for something that uses the type.
- A struct ends the circle, as it has a name in C: `type A = struct { b::B*? other; };` is fine.

Not taken:

- A struct for each abstract type that is never defined, `struct Total*`. That is what a C programmer writes by hand, and there `lib.c` includes the header and uses the struct too. In Clam a `Total` can be an `int`, and then the two files differ.
- `void*` for every pointer in the type of a function, which each function converts back. All Clam files then agree. But C calls a callback with its own type, as an `int(int*)`, and that is not the type of a function that takes a `void*`.

#### Two modules can declare one C symbol, with one type

C has one `abs` for the whole program. So a module that sees two `extern` declarations of it must find one type in them:

```c
// a.clm
extern int abs(int n);
```
```c
// b.clm
extern long abs(long n);       // wrong, but nothing in this file says so
```
```c
// main.clm
module a = #include "a";
module b = #include "b";       // error: `abs` is declared `extern` with different types

int main() {
    return 0;
}
```

```
error: `abs` is declared `extern` with different types
  2 │  module b = #include "b";       // error: `abs` is declared `extern` with different types
    │             ^^^^^^^^^^^^ `b` declares it as `long(long)`
    = note: `a` declares it as `int(int)`
```

- It is an error also if `main` uses neither. One of the two is wrong, and a call of it is undefined behaviour in C.
- A module sees what it declares itself, and what it can reach through its includes. If `main` includes `c`, which includes `a` and `b`, the error is in `c` only.
- If `c.clm` includes `b` and `c.clmi` does not, `main` can include `a` and `c` with no error. Nothing that is compiled by itself sees both then.
- Two structs of two modules are two types, also with the same members. An `extern` function that takes one has to be declared in one module, or with a struct that both include.

A type that is abstract to the module can be any type, so a difference in one is no error by itself:

```c
// lib.clmi
type Time;
Time* start();
extern long time(Time* now);               // `main` can't tell whether a `Time` is a `long`
```
```c
// lib.clm
type Time = long;                          // it is, so the two are the same
Time kept = 0;

Time* start() {
    return &kept;
}
```
```c
// raw.clm
extern long time(long* now);
```
```c
// main.clm
module lib = #include "lib";
module raw = #include "raw";

int main() {
    long now = 0;
    return lib::time(lib::start()) <= raw::time(&now) ? 0 : 1;
}
```

`main` can't know that `Time` is a `long`. If `lib.clm` includes `raw`, it does know, and has the error if `Time` is an `int`.

If `main` uses both, as here, the compiler finds out what `Time` is when it writes the C. With `type Time = int;` in `lib.clm` the program has no meaning in C, so it is an error. The types in it are those that `main` can see:

```
error: `time` is declared `extern` with different types
  2 │  module raw = #include "raw";
    │               ^^^^^^^^^^^^^^ `raw` declares it as `long(long*)`
    = note: `lib` declares it as `long(Time*)`
    = note: they differ also where the abstract types are known
```

The alternative was to report only a use of both. Then a wrong declaration would stay hidden until some module uses the other one, and the error would be in that module.

### `using`

`using` lets a module's names be written without their path:

```c
using std::name;       // one name
using std::{a, b};     // several
using module std;      // every name in std, as OCaml's open
```

- The syntax is C++'s and the braces are Rust's. `using` is a keyword.
- It is allowed at module level only, for now. In a function it is an error.
- Provisional: the path in a `using` or in an alias sees only the modules and `using`s above it. The path of a module type is read the same way. See "The order of `using`s and aliases" below.
- It only gives another way to write a name: `a` and `std::a` are the same entity. `using std::vec` brings in whatever `vec` names, which can be an entity, a module and a module type at once.
- As with OCaml's `open`, the names are not members of the module that has the `using`, and one in a `.clmi` is not in effect in the `.clm`.
- Tags are not brought in. `struct libc::stat` stays the only spelling.
- Clashes follow Rust. A name in `using std::a` counts as declared there, so another `a` in the module is an error. The names of `using module` are weaker: whatever else the module declares hides them, and a name that two of them give is an error only where it is used. One entity that arrives twice is not a clash, which C headers rely on: `size_t` is in most of them. OCaml's rule, that the last `open` wins, was rejected because functions and types do not depend on the order of declarations, and because a library that adds a name could silently change what a program means.

#### The order of `using`s and aliases

Provisional. Functions, types and variables can be used above their declaration. The path in a `using`, an alias or a module type sees only what is above it. The examples use these three files:

```c
// std/vec.clm
int count = 0;
```
```c
// std.clm
module vec = #include "std/vec";
```
```c
// vec.clm
int count = 1;
```

```c
module std = #include "std";
using module std;
module v = vec;                  // fine: `std::vec`, from the `using` above

int f() { return w::count; }     // fine: a function sees the whole module
module w = vec;
```

Reading these paths from the top means that no path can lead back to itself:

```c
module a = b;                    // error: `b` is used before it is defined
module b = a;
module type T { module type Inner = T; }     // error: there is no `T` until its `}`
```

In Rust the order means nothing and each `use` sees the others. The compiler then has to go through them again and again until nothing changes, and needs a separate error for cycles such as this one. OCaml's `open` goes in order, as here.

A name that the module itself declares further down is an error, and is not looked up in the `using`s above:

```c
module std = #include "std";
using module std;
module v = vec;                  // error: `vec` is used before it is defined
module vec = #include "vec";
```

Otherwise `vec` would be `std::vec` on the third line and the module's own `vec` everywhere else in the file, including in functions above that line.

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

A struct can have a pointer to itself or a slice of itself, and not a pointer to an array of itself, which C can't declare either:

```c
type Tree = struct { int value; Tree[] children; };   // a slice is a pointer to one, and a length
type Node = struct { int value; Node[3]* next; };     // error: the elements of an array need the
                                                      //        type that is being defined
```

`type` is always an alias. It names whatever type the right-hand side denotes and never creates one. This is an axiom: replacing an alias with the type it names never changes what a program means. Whether two types are the same depends on the kind of type expression:

- **Structural**: `T*`, `T*?`, `T[]`, `T[4]`, `R(A)*`. Two of these are the same type when their parts are the same.
- **Generative**: `struct { ... }`, `union { ... }`, `enum { ... }`, `enum union { ... }`. Each body written in the source is a new type, distinct from every other, whatever its members are.

```c
type A = struct { int x; };
type B = struct { int x; };   // a different type from A
type C = A;                   // the same type as A
type P = A*;                  // the same type as C*
```

`const` is not a type of its own. It belongs to a place, or to what a pointer or a slice points to, where it is a part of that type:

```c
int read(const int* p) { return *p; }

int main() {
    const int limit = 3;
    auto copy = limit;           // an `int`: the value of a `const int` has no `const`
    copy = 4;                    // fine: `copy` is another place
    int* p = &copy;
    int* q = &limit;             // error: `&limit` is a `const int*`, another type than `int*`
    return read(p) + read(&limit);
}
```

`const` says what can be done with a place. A value that is read from the place is only a value, so there is nothing for a type `const int` to say of it. Through a pointer it has to be in the type, as the pointer is all that `read` has.

- Functors are applicative: applying the same functor to the same arguments gives the same types (see "Modules that are made in the same way have the same types"). Precisely, a generative type's identity is the position of its body in the source, plus the module arguments of any functors enclosing it and the type arguments of the definition it belongs to.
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

- A function with no parameters is written `f()`, as in C23. `f(void)` is an error, "`(void)` is not supported", with the help "write `()` for a function with no parameters". Here it would mean one parameter of type `void`, and it is the line of C that people write most often.
- `void*` follows from that: it is a pointer to the empty struct, and reading through one gives `{}`. C's `void*` is the same type. Any pointer to a value converts to it, so that `free(p)` is written as in C.
- `sizeof(void)`, and `p[i]` and `p + i` of a `void*`, are errors. Clang takes the size of `void` to be 1 there, so with 0 the same code would mean something else. `struct {}` has size 0 in clang too, and allows all of them.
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
- Pointers in imported C headers are `T*?` unless the header says otherwise, as with `_Nonnull` or the attribute `nonnull` (see "A parameter that a C header marks as non-null is a `T*`").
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
- An abstract type cannot be a function type. Code that knows only `type T;` can do what every pointer to a value allows, and a function pointer does not allow it:

  ```c
  module type Any {
      type T;
      T* get();
  }

  module keep(elem : Any) {
      const elem::T* view(elem::T* p) {
          return p;                      // a function type cannot be `const`
      }

      void* opaque(elem::T* p) {
          return p;                      // a function pointer does not become a `void*`
      }
  }
  ```

  `keep` is right for every `T` that is a type of values, and it is checked once, with no `T` known. With `int(int)` for `T` both functions would be wrong. The alternative was to forbid both for every abstract type, which takes them from all code for a rare case. A module type can define the type, as `type Fn = int(int);`, or the module can make `T` the pointer, `int(int)*`. In OCaml there is no such rule, as a function is a value like any other.
- `foo(a, b) * c;` is a declaration under the declaration-wins rule.

#### `restrict` on a parameter is a part of the function type

A `restrict` on a parameter itself is a part of the function type: `int(int* restrict, int* restrict, int)` and `int(int*, int*, int)` are two types. A pointer to a function converts to a pointer to a function type that adds such a `restrict`, and never to one that drops it (see "A pointer to a function can be used as one of a supertype").

```c
int sum(int* restrict a, int* restrict b, int n) { return *a + *b + n; }

int plain(int* a, int* b, int n) { return *a + *b + n; }

int(int*, int*, int)* f = sum; // error: mismatched types, the pointer would drop the `restrict` of `sum`
int(int* restrict, int* restrict, int)* g = plain; // fine: the pointer adds a promise that `plain` does not need

int call(int* p, int* q) {
    return g(p, q, 4); // fine: a caller through `g` keeps the promise, and `plain` ignores it
}
```

```
error: mismatched types
    ┌─ sum.clm:5:27
  5 │  int(int*, int*, int)* f = sum; // error: mismatched types, the pointer would drop the `restrict` of `sum`
    │                            ^^^ expected `int(int*, int*, int)*`, found `int(int* restrict, int* restrict, int)*`
```

C drops the `restrict` from the type of a function (C23 6.7.7.4), so a pointer of the type of `f` can hold `sum`, and `f(p, p, 4)` breaks a promise that nobody can see. With the `restrict` in the type, the promise travels with the pointer. Adding it is safe, as `const` can be added to what a pointer points to: a caller through `g` promises more than `plain` needs.

An argument is passed to an `int* restrict` as in any call: it is a copy, so an `int*` is fine there. This also makes a redeclaration without the `restrict` one of another type: `` `scale` redeclared with a different type`` (see "The declarations of a function agree on what a caller sees").

#### A pointer to a function can be used as one of a supertype

Decided (2027-01-02). A type is a subtype of another if each of its values can be used as the other with no change, also to C. Three things are in a type of Clam and not in the one of C. Each is a promise, and the pointer with the promise is the subtype:

| subtype | supertype | the promise |
|---|---|---|
| `T*` | `T*?` | it is not null |
| `T* restrict` | `T*` | it is the only way to what it points to |
| a pointer to a `desc_t` with the alignment 16 | a pointer to a `struct desc` with the alignment 8 | the address is a multiple of 16 |

One rule takes them through a function type: the results go the same way, and the parameters the other way round, since there the caller makes the promise. So a function can be used as one that asks more of its caller, or that promises less about its result:

```c
// own.h
struct desc { unsigned long addr; unsigned int len; unsigned int flags; };    // 16 bytes, aligned to 8
typedef struct desc desc_t __attribute__((aligned(16)));
```

```c
// functions.clm
module own = #include "own.h";

int careful(int*? p) { return p == nullptr ? 0 : *p; }

int trusting(int* p) { return *p; }

int sum(int* a, int* b) { return *a + *b; }

int length(struct own::desc* d) { return (int)d.len; }

int(int*)* f = careful; // fine: a caller through `f` gives no null, and `careful` takes more than that
int(int*?)* g = trusting; // error: mismatched types, a caller through `g` could give a null
int(int* restrict, int* restrict)* h = sum; // fine: a caller promises what `sum` does not need
int(own::desc_t*)* i = length; // fine: a multiple of 16 is a multiple of 8

int* counter() { return &count; }

int count = 0;
int*?()* j = counter; // fine: a result goes the same way as the pointer, so it can promise more

int apply(int(int*)* callback) { return callback(&count); }

int(int(int*?)*)* k = apply; // fine: `apply` is given a `careful`, and gives it no null

module type Reader { int read(int* p); }

module lenient {
    int read(int*? p) { return careful(p); }
}

module reader : Reader = lenient; // fine: the same rule, for a module and its module type
```

```
error: mismatched types
    ┌─ functions.clm:12:17
 12 │  int(int*?)* g = trusting; // error: mismatched types, a caller through `g` could give a null
    │                  ^^^^^^^^ expected `int(int*?)*`, found `int(int*)*`
```

`careful` takes every pointer, so it does no harm that a caller through `f` promises more. A caller through `g` may give a null, and `trusting` would read through it. A function in a parameter turns the direction around twice: `apply` gives no null to what it calls, so what it is given may be a function that takes one.

The rule holds at any depth of functions in functions, and for a pointer to a function that may be null. It is the one rule for a conversion and for a module against its module type, also for the argument of a functor and a `.clm` against its `.clmi`. Two declarations in one file, an `extern`, and a module type inside another have the same type.

**What is not in it.** A conversion that C has to make, or that gives another type in C, is only for the outermost pointer or value, as in C: to `const`, `volatile` or `void*`, from an array to a slice, and between numbers. In a function type such a difference is an error:

```c
// nodes.clm
type Node = struct { int value; };

int value(const Node* node) { return node.value; }

int(Node*)* f = value; // error: mismatched types

int call(Node* node) {
    return value(node); // fine: a conversion of the outermost pointer, which is made at the call
}
```

```
error: mismatched types
    ┌─ nodes.clm:5:17
  5 │  int(Node*)* f = value; // error: mismatched types
    │                  ^^^^^ expected `int(Node*)*`, found `int(const Node*)*`
```

Reading through a `const Node*` is fine for every `Node*`. But `int(const Node*)` and `int(Node*)` are two types in C, and a call of a function through a pointer to another type is undefined (C23 6.5.3.3). Clang's `-fsanitize=function` stops the program there. Two slices whose elements have different alignments are two types in the C that is generated, so slices in a function type are the same too.

It costs nothing when the program runs. Both sides are one type in C, so the C has no cast, and the C compiler checks that they are.

Alternatives not taken:

- A rule for each promise, and each place where it can be. The direction has to be worked out again in each, and the gaps between the rules are found one by one.
- Types that must be the same. A C header can ask for a promise on one system and not on another. Then no type accepts such a function on both, and portable code needs a cast, which hides every other mistake.
- A function around the one that is converted, which could also convert a `const`. It would be code that the program does not show, and two pointers to one function would differ.

#### The pointer with `restrict` is the portable one

glibc declares `memcpy` and `strcpy` with `restrict` on their pointers, and marks them as non-null. Apple's Libc does neither. A function of a C header has the `restrict` of its declarations (see "A function of a C header has the `restrict` that every declaration of it has"), so `string::memcpy` has two types, one on each system. The type with both promises accepts both:

```c
// copy.clm
module string = #include "<string.h>";

type Copy = void*?(void* restrict, const void* restrict, size_t);
type Plain = void*?(void*?, const void*?, size_t);

Copy* strict = string::memcpy; // fine on Linux (the same type) and on macOS (a caller promises more than is asked)
Plain* plain = string::memcpy; // error on Linux: mismatched types, as it drops both promises
```

On Linux:

```
error: mismatched types
    ┌─ copy.clm:7:16
  7 │  Plain* plain = string::memcpy; // error on Linux: mismatched types, as it drops both promises
    │                 ^^^^^^^^^^^^^^ expected `void*?(void*?, const void*?, unsigned long)*`, found `void*?(void* restrict, const void* restrict, unsigned long)*`
```

The `restrict` is the documented contract of `memcpy` (C23 7.26.2.1), on every system, so the type that says it is the right one to write.

#### Behind a second pointer the types are the same

```c
// deep.clm
int careful(int*? p) { return p == nullptr ? 0 : *p; }

int trusting(int* p) { return *p; }

int(int*?)* held = careful;
int(int*)** deep = &held; // error: mismatched types

int call() {
    return held(nullptr); // after `*deep = trusting;`, `trusting` would get the null
}
```

```
error: mismatched types
    ┌─ deep.clm:6:20
  6 │  int(int*)** deep = &held; // error: mismatched types
    │                     ^^^^^ expected `int(int*)**`, found `int(int*?)**`
```

`deep` is C's `char**` to `const char**`: through it, a function that needs a promise can be stored where a caller does not keep it. So what a pointer points to must be the same, if it is not itself a function, and so must the elements of an array and a slice. Only the alignment of what it points to can differ, as no store changes that.

A parameter that is a pointer to a function is no such place, as nothing is stored in it. It follows the rule:

```c
// restrict.clm
int sum(int* restrict a, int* restrict b) { return *a + *b; }

int plain(int* a, int* b) { return *a + *b; }

int apply_plain(int(int*, int*)* f) { return 0; }

int apply_strict(int(int* restrict, int* restrict)* f) { return 0; }

int(int(int*, int*)*)* nested = apply_strict; // fine: `apply_strict` keeps a promise that its argument does not need
int(int(int* restrict, int* restrict)*)* other = apply_plain; // error: mismatched types, `apply_plain` does not keep it
```

```
error: mismatched types
    ┌─ restrict.clm:10:50
 10 │  int(int(int* restrict, int* restrict)*)* other = apply_plain; // error: mismatched types, `apply_plain` does not keep it
    │                                                   ^^^^^^^^^^^ expected `int(int(int* restrict, int* restrict)*)*`, found `int(int(int*, int*)*)*`
```

Until 2027-01-02 `nested` was an error too, as the types in a parameter had to be the same.

#### A pointer to a function gains a `restrict` wherever a coercion applies

It is a coercion, so it applies where the others do: an initializer, an assignment, an argument, a `return`, and a member of a braced initializer. Of two operands of `?:` that differ so, one must convert to the other, and the result has the type of the other. If neither does, the operands differ:

```c
int sum(int* restrict a, int* restrict b) { return *a + *b; }

int plain(int* a, int* b) { return *a + *b; }

int first(int* restrict a, int* b) { return *a + *b; }

int second(int* a, int* restrict b) { return *a + *b; }

int pick(bool b, int* p, int* q) {
    auto either = b ? plain : sum; // fine: `plain` converts to the type of `sum`, which `either` has
    auto neither = b ? first : second; // error: neither converts to the other
    return either(p, q);
}
```

```
error: cannot apply `?:` to `int(int* restrict, int*)*` and `int(int*, int* restrict)*`
    ┌─ pick.clm:11:20
 11 │      auto neither = b ? first : second; // error: neither converts to the other
    │                     ^^^^^^^^^^^^^^^^^^ the operands have different types
```

A type for `neither` exists, `int(int* restrict, int* restrict)*`, to which both convert. But the compiler would have to make it up, where `?:` elsewhere takes the type of one operand, and no use for it is known.

A cast converts any pointer to a function to any other, as in C, and one that drops a `restrict` gets a warning (see "A cast that drops a `restrict` of a parameter is a warning"). A redeclaration compares the types exactly, as it did before. The matching of a module against its module type takes the same rule as a conversion (see "A module's function can leave out a `restrict` that its module type has").

Alternatives not taken:

- Exact match, in both directions, which was the rule before. No type then accepts `string::memcpy` both on Linux and on macOS, so portable code needs a cast, which hides every other mistake too.
- C's rule, where `restrict` is dropped from a function type, for a function of a header, or for all. The type is then portable, but the promise is lost, and `f(p, p, 4)` above is accepted.

#### A cast that drops a `restrict` of a parameter is a warning

Decided (2027-01-01). A cast between pointers to functions that drops a `restrict` on a parameter itself is accepted with a warning. One that adds it gets none, and the other casts between pointers to functions are as before:

```c
int sum(int* restrict a, int* restrict b, int n) { return *a + *b + n; }

int plain(int* a, int* b, int n) { return *a + *b + n; }

long wide(long* a, long* b) { return *a + *b; }

int twice(int* p) {
    auto loose = (int(int*, int*, int)*)sum; // warning: drops the `restrict` of parameter 1
    auto strict = (int(int* restrict, int* restrict, int)*)plain; // fine: no cast is needed here
    auto other = (int(int*, int*)*)wide; // fine: no `restrict` is dropped, as before
    return loose(p, p, 1); // what the cast lets through: `sum` gets `p` twice
}
```

```
warning: casting `int(int* restrict, int* restrict, int)*` to `int(int*, int*, int)*` drops `restrict` from parameter 1
    ┌─ sum.clm:8:18
  8 │      auto loose = (int(int*, int*, int)*)sum; // warning: drops the `restrict` of parameter 1
    │                   ^^^^^^^^^^^^^^^^^^^^^^^^^^ a call through the result need not keep the promise
```

The warning names the first parameter that loses its `restrict`. Only the parameters of the function that the pointer points to are looked at, as far as both have them. A pointer behind another, as `(int(int*)**)`, gets no warning.

A cast is C's way to say "I know better", so it stays legal: C code that stores `memcpy` in a pointer without the `restrict` has to keep working. But a lost promise is how two overlapping pointers reach a function that forbids it, with nothing in the call to show it. So it is code that is valid but often a mistake, which is a warning ("Errors and warnings"). Adding a `restrict` is safe, and needs no cast.

Alternatives not taken:

- No warning, as in C. Then the one conversion that the type system forbids goes through a cast without a trace.
- An error. C code that does this on purpose, such as a table of functions of one type, could then not be written at all.

#### A function of a C header has the `restrict` that every declaration of it has

A function of a C header has a `restrict` on a parameter itself in its type when every declaration of it, in the headers that the file reaches, has that `restrict`. If one of them lacks it, the parameter has none, as in C.

With glibc, whose `memcpy` has `restrict` on both pointers:

```c
// copy.clm
module string = #include "<string.h>";

void*?(void*?, const void*?, size_t)* copy = string::memcpy; // error: mismatched types
void*?(void* restrict, const void* restrict, size_t)* strict = string::memcpy; // fine: the type that glibc declares

void fill(char* to, const char* from) {
    string::memcpy(to, from, 8); // fine: a call is as before
}
```

```
error: mismatched types
    ┌─ copy.clm:3:46
  3 │  void*?(void*?, const void*?, size_t)* copy = string::memcpy; // error: mismatched types
    │                                               ^^^^^^^^^^^^^^ expected `void*?(void*?, const void*?, unsigned long)*`, found `void*?(void* restrict, const void* restrict, unsigned long)*`
```

The `restrict` in the declaration of `memcpy` is its documented contract (C23 7.26.2.1). Without it in the type, `copy(buf + 1, buf, 8)` would break the contract with nothing to say so, which is what the rule for Clam's own functions is there to stop.

A header can declare a function more than once, with the `restrict` and without it, as C allows. Clang gives every later declaration the type of the first, so the compiler reads the parameters of each declaration, and keeps a `restrict` only where all of them have it:

```c
// own.h
int first(int *restrict out, int n);
int first(int *out, int n);

int second(int *out, int n);
int second(int *restrict out, int n);

int both(int *restrict out, int n);
int both(int *restrict out, int n);
```

```c
// main.clm
module own = #include "own.h";

int(int*?, int)* a = &own::first; // fine: the second declaration has no `restrict`
int(int*?, int)* b = &own::second; // fine: nor has the first, in the other order
int(int*? restrict, int)* c = &own::both; // fine: every declaration has it

int(int*? restrict, int)* d = &own::first; // fine: the pointer adds the `restrict`
int(int*?, int)* e = &own::both; // error: mismatched types
```

```
error: mismatched types
    ┌─ main.clm:8:22
  8 │  int(int*?, int)* e = &own::both; // error: mismatched types
    │                       ^^^^^^^^^^ expected `int(int*?, int)*`, found `int(int*? restrict, int)*`
```

So the type never depends on which declaration comes first. The headers that a file reaches are one set of names, as the headers that a C file includes are: those that it imports itself, and those that the modules that it includes import, and so on (see "Importing C headers"). A declaration without the `restrict` in any of them counts, and one in a header that the file does not reach does not:

```c
// strict.h
int first(int *restrict out);
```

```c
// plain.h
int first(int *out);
```

```c
// strict.clmi
module h = #include "strict.h";
```

```c
// plain.clmi
module h = #include "plain.h";
```

```c
// checked.clmi
module strict = #include "strict";

module type Plain { int first(int*? out); }

module loose : Plain = strict::h; // error: `checked` reaches only `strict.h`, which has the `restrict`
```

```c
// main.clm
module strict = #include "strict";
module plain = #include "plain"; // read before `checked`, which does not reach it
module checked = #include "checked";

int(int*?)* from_strict = &strict::h::first; // fine: `main` reaches `plain.h`, so `first` has no `restrict` here
```

```
error: `first` does not have the type that the module type gives it
    ┌─ checked.clmi:5:24
  5 │  module loose : Plain = strict::h; // error: `checked` reaches only `strict.h`, which has the `restrict`
    │                         ^^^^^^^^^ expected `int(int*?)`, found `int(int*? restrict)`
```

`checked` has the same error whatever is read before it, as a module means the same wherever it is included from. The join of every header of the program was not taken: `checked` was then accepted when `main` read `plain` before it, and rejected otherwise.

A member of a module type without a `restrict` is not matched by a function of a header whose declarations all have it, and a member with one is matched by a function with it or without it (see "A module's function can leave out a `restrict` that its module type has"):

```c
// types.clm, with the own.h above
module type Strict { int both(int*? restrict out, int n); }

module type Loose { int first(int*? restrict out, int n); }

module type Plain { int both(int*? out, int n); }

module a : Strict = #include "own.h"; // fine: every declaration of `both` has the `restrict`
module b : Loose = #include "own.h"; // fine: `first` has none, and a caller keeps the promise of `Loose`
module c : Plain = #include "own.h"; // error: `both` has the `restrict`, which `Plain` does not give it
```

```
error: `both` does not have the type that the module type gives it
    ┌─ types.clm:9:20
  9 │  module c : Plain = #include "own.h"; // error: `both` has the `restrict`, which `Plain` does not give it
    │                     ^^^^^^^^^^^^^^^^ expected `int(int*?, int)`, found `int(int*? restrict, int)`
```

The cost: code that takes the address of `memcpy`, `strcpy`, `printf` and the like into a function pointer type writes the `restrict` there. A call is as before. The type is the one that the system's headers declare, so it can differ between systems where their headers differ. A pointer type with the `restrict` accepts the function on each of them (see "The pointer with `restrict` is the portable one").

An array parameter written `int a[restrict]` is read without its `restrict`: libclang shows such a parameter as the array that it is written as, which has no qualifiers of its own, and not as the `int *restrict` that C makes of it.

Alternatives not taken:

- C's rule, where a function of a header never has the `restrict`. `int(int*?, int)* plain = &own::both;` would be accepted, and so would a member of a module type without the `restrict`, matched by `both`.
- A `restrict` if any declaration has it. That adds a promise that some declaration does not make.

#### A parameter that a C header marks as non-null is a `T*`

Decided (2027-01-02). A C header can say that an argument must not be null. The parameter then has the type `T*`, and not `T*?`, in whatever way the header says it:

```c
// text.h
int length(const char *text) __attribute__((nonnull));
int copy(char *to, const char *from, int *count) __attribute__((nonnull(1, 2)));
int first(int values[static 1]);
int print(const char *format, ...) __attribute__((nonnull));
```

```c
// main.clm
module text = #include "text.h";

int measure(const char*? name) {
    int sum = text::length(name); // error: mismatched types, `name` may be null
    sum += text::length(nullptr); // error: mismatched types
    sum += text::length(name!); // fine: stops the program if it is null
    if (name == nullptr) return sum;
    return sum + text::length(name); // fine: a `const char*` here
}

int(const char*)* f = text::length; // fine: this is its type
int(const char*?)* g = text::length; // error: a caller through `g` could give a null

int fill(char* to, int* values) {
    text::copy(to, c"text", nullptr); // fine: the third parameter has no mark, so it is an `int*?`
    return text::first(values); // fine: and a null would be an error, as for a mark
}
```

```
error: mismatched types
    ┌─ main.clm:4:28
  4 │      int sum = text::length(name); // error: mismatched types, `name` may be null
    │                             ^^^^ expected `const char*`, found `const char*?`
    = note: the C header says that this argument must not be null
    = help: check it first, as in `if (p)`, or use `p!` if it is never null
error: mismatched types
    ┌─ main.clm:5:25
  5 │      sum += text::length(nullptr); // error: mismatched types
    │                          ^^^^^^^ expected `const char*`, found `nullptr_t`
    = note: the C header says that this argument must not be null
    = note: only a `T*?` can be null
error: mismatched types
    ┌─ main.clm:12:24
 12 │  int(const char*?)* g = text::length; // error: a caller through `g` could give a null
    │                         ^^^^^^^^^^^^ expected `int(const char*?)*`, found `int(const char*)*`
```

These marks count: `_Nonnull`, the attribute `nonnull` of a function or of one parameter, also as `[[gnu::nonnull]]`, and an array with a length after `static`. C says itself that `first` needs at least one element (C23 6.7.7.4), so its argument is not null either.

The type is that of the function everywhere: in a call, for a pointer to it, and against a module type. So a mark goes wherever the function goes, as a `restrict` does (see "A pointer to a function can be used as one of a supertype").

**Why.** A null there is undefined in C. Compilers rely on the mark, and can remove a check for null before or after the call. Clam has a type that says what the header says, so the mistake is found when the program is compiled.

**What it costs.** glibc marks most pointers of `<string.h>` and `<stdio.h>`, and declares `stderr` as a `FILE*` that can be null as any other. So `stdio::fprintf(stdio::stderr!, c"...")` needs the `!` on Linux. Apple's Libc has hardly any marks, and accepts it with and without. So the `!` is the portable way:

```c
// string.clm
module string = #include "<string.h>";
module stdio = #include "<stdio.h>";

type Copy = void*?(void* restrict, const void* restrict, size_t);

Copy* copy = string::memcpy; // fine on Linux (the same type) and on macOS (a caller promises more than is asked)

int main() {
    stdio::fprintf(stdio::stderr!, c"done\n"); // the `!` is needed on Linux, and right on both
    return 0;
}
```

The results of `malloc`, `fopen` and `getenv` can be null, and have to be checked before they are given to such a function. That was a mistake before too. A standard library of Clam's own can make this easier later.

**Several declarations.** A parameter is a `T*` if one of the declarations that the file reaches marks it, as the caller has to keep what each of them asks for:

```c
// own.h
int first(int *p);
int first(int *p) __attribute__((nonnull));
```

`first` is an `int(int*)` here, in either order of the two. In a file that reaches only a header with the first declaration, it is an `int(int*?)`. A `restrict` is the other way round, and has to be in every declaration (see "A function of a C header has the `restrict` that every declaration of it has"): without it in one of them, C lets a caller do more.

**A result** is a `T*` if the header marks it, with `_Nonnull` or the attribute `returns_nonnull`. C leaves it undefined if such a function returns a null, and compilers remove a check for it:

```c
// names.h
__attribute__((returns_nonnull)) const char *name(int id);
const char *nickname(int id);
```

```c
// names.clm
module names = #include "names.h";

char initial(int id) {
    const char*? short_name = names::nickname(id); // a `const char*?`: the header says nothing
    if (short_name != nullptr) return *short_name;
    return *names::name(id); // fine: a `const char*`, which needs no check
}

const char*?(int)* find = names::name; // fine: a caller through `find` checks for a null that never comes
```

**What is not in the type.**

- An argument for the `...` has no parameter. `text::print(c"%s", nullptr)` is accepted with a warning, where clang sees the null, and one that is only null when the program runs is not found.
- Clang does not tell of an attribute inside the type of a pointer to a function, as in `typedef int (*callback)(int *) __attribute__((nonnull));`. Only `_Nonnull` counts there.

Alternatives not taken:

- A check when the program runs, at each call. It finds the mistake only when it happens, and not in a call through a pointer, and every call pays for it.
- A warning. Clang gives one only for a null that is written there, and a program that C leaves undefined would compile.
- Nothing, as in C.

#### A function type of a C header keeps the `restrict` that it is written with

Decided (2027-01-01). A function type in a header that is not the type of a declared function keeps a `restrict` on a parameter itself as it is written: in a typedef of a function type or of a pointer to one, in a member of a struct, and in a parameter of a function that is a pointer to a function. Each of these has one declaration, so this is the rule of "every declaration" above, with one declaration.

```c
// own.h
int say(const char *restrict format, ...);

typedef int (*printer)(const char *restrict format, ...);
typedef int (*plain_printer)(const char *format, ...);

struct ops {
    int (*copy)(char *restrict to, const char *restrict from);
    int (*loose)(char *to, const char *from);
};

int twice(int (*f)(char *restrict to));
int twice(int (*f)(char *to));
```

```c
// main.clm
module c = #include "own.h";

int strict(char*? restrict to, const char*? restrict from) { return 0; }

int loose(char*? to, const char*? from) { return 0; }

int strict_one(char*? restrict to) { return 0; }

c::printer a = c::say; // fine: the typedef has the `restrict` of `say`
c::plain_printer b = c::say; // error: the typedef has no `restrict`, which `say` needs

struct c::ops ops = { strict, loose }; // fine: each has the type of its member
struct c::ops bad = { loose, strict }; // error: the member `loose` has no `restrict`, which `strict` needs

int call() {
    return c::twice(strict_one); // error: one declaration of `twice` gives `f` no `restrict`, so it has none
}
```

```
error: mismatched types
    ┌─ main.clm:10:22
 10 │  c::plain_printer b = c::say; // error: the typedef has no `restrict`, which `say` needs
    │                       ^^^^^^ expected `int(const char*?, ...)*?`, found `int(const char*? restrict, ...)*`
error: mismatched types
    ┌─ main.clm:13:30
 13 │  struct c::ops bad = { loose, strict }; // error: the member `loose` has no `restrict`, which `strict` needs
    │                               ^^^^^^ expected `int(char*?, const char*?)*?`, found `int(char*? restrict, const char*? restrict)*`
error: mismatched types
    ┌─ main.clm:16:21
 16 │      return c::twice(strict_one); // error: one declaration of `twice` gives `f` no `restrict`, so it has none
    │                      ^^^^^^^^^^ expected `int(char*?)*?`, found `int(char*? restrict)*`
```

So a typedef with the `restrict` of the functions that it is meant for takes them with no cast, as `printer` takes `say`, and the normal rules apply: a pointer adds a `restrict`, and never drops one. A parameter of a declared function that is a pointer to a function keeps the `restrict` only where every declaration has it, as the parameters themselves do. A function that calls `f` may then call it without the promise, so only a function that does not need it is accepted.

In glibc this concerns the members `gl_stat` and `gl_lstat` of `glob_t`, and the variable `argp_program_version_hook`, whose types have `restrict` on their parameters. `stat` and `lstat`, declared with the `restrict`, can now be stored in `gl_stat` and `gl_lstat`, and a value read from them no longer converts to a type without it.

Alternatives not taken:

- C's type, without the `restrict`, as before. Then the typedef `printer` takes only a function without the `restrict`, so `c::say` needs a cast, and the cast hides every other mistake.

#### A pointer keeps the alignment that a typedef of a C header gives

A typedef in C can give a type more or less alignment than it has by itself. It is kept, and it is a property of a place, as `const` is, and not of a value:

```c
// virtio.h
struct desc { unsigned long addr; unsigned int len; unsigned int flags; };    // 16 bytes, aligned to 8
typedef struct desc desc_t __attribute__((aligned(16)));
typedef unsigned int packed_uint __attribute__((aligned(1)));

struct ring { unsigned int count; desc_t *first; };

unsigned int length(const packed_uint *at);    // `at` can be an odd address
```

```c
// main.clm
module virtio = #include "virtio.h";

int main() {
    virtio::desc_t desc = {};               // a place with the alignment 16
    struct virtio::desc plain = {};         // one with its own alignment, 8

    struct virtio::ring ring = { 1, &desc }; // fine: `&desc` is a `virtio::desc_t*`
    ring.first = &plain;                    // error: `plain` is only aligned to 8

    plain = desc;                           // fine: a value has no alignment
    struct virtio::desc* any = &desc;       // fine: 16 is more than the 8 that it asks for

    unsigned int n = 3;
    return (int)virtio::length(&n);         // fine: 4 is more than 1
}
```

```
error: mismatched types
    ┌─ main.clm:8:18
  8 │      ring.first = &plain;
    │                   ^^^^^^ expected `alignas(16) struct desc*?`, found `struct desc*`
    = note: what it points to has to be at a multiple of 16, and this can be at any multiple of 8
    = help: declare what it points to as a `desc_t`
```

C has no error here, and the program is undefined: `length` and every user of `ring.first` may take for granted what the header says.

**Where it is.** With `const`, in the two same places: of a variable, a member or an element, and of what a pointer or a slice points to. `&` takes it from the place to the pointer, and `*` back. What is read from the place does not have it, and neither does a parameter or a result in the type of a function. `type D = virtio::desc_t;` passes it on.

**A part of a place** has the alignment that it is declared with:

| the place | its alignment | why |
|---|---|---|
| `desc.addr` | 8, its own | also if it is the first member, which happens to be at a multiple of 16: otherwise `auto p = &desc.addr;` could not point to another `long` later |
| `descs[1]` of `virtio::desc_t[4] descs` | 16 | the size, 16, is a multiple of 16 |
| `p->len` of a pointer to a struct with the alignment 1 | 1 | nothing in it can be relied on to have more |

**Conversion.** A pointer converts to one that asks for the same alignment or for less. To more is an error, and so is any difference behind a second pointer, as for `const`. An explicit cast is allowed, and the program then says that the address is right. A `void*` asks for none. In a function type it is a promise, as in "A pointer to a function can be used as one of a supertype".

**Less than its own.** A read or a write through a `virtio::packed_uint*` is right at every address. The C that is generated reads it through such a typedef.

**In a functor**, `elem::Key` can be `virtio::desc_t`. Each `Key` in the body is then a place with the alignment 16, and each `Key*` points to one. A type whose size is not a multiple of its alignment, as `typedef int wide __attribute__((aligned(16)));`, is rejected there: the body can have a `Key[2]`, and C does not allow that array either ("alignment of array elements is greater than element size").

**Two types** are one only if the alignments are the same, as for `const`. So they cannot be two declarations of one function in one file. A `.clm` that defines `void fill(struct virtio::desc* to)` matches a `.clmi` that declares `void fill(virtio::desc_t* to);`, as the function needs less than its callers promise. The other way is an error.

A struct with no tag that has its alignment from its only name keeps it as its own: `typedef struct { long at; long next; } Block __attribute__((aligned(16)));`.

Not taken: an alignment in the type of a value, as it would make `desc_t` and `struct desc` two types where C has one. And an error for every such typedef, as the headers that have them, as `linux/virtio_ring.h`, could then not be used in full.

`alignas` in Clam, when it is there, is the same property. `&` of a member of a packed struct stays an error for now.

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
- An enum that comes from a C header is an integer type, for now, and so are its enumerators. Each has the type that the C compiler gives it: `enum m::color` is another name for `unsigned int` if no enumerator is negative and no type is written, as clang has it, though its enumerators are `int`. With any other type, `color - 1 > 0` would mean something else than in C. C headers use enums for sets of flags, `READ | WRITE`, whose value no enumerator has, and nothing in a header says which kind an enum is. This is not consistent with the enums written here, and may change.

#### An enumerator can name one below it at module level

At module level, the value of an enumerator can name an enumerator written below it in its own enum. Module-level names can be used before they are declared, and an enumerator is one of them. In a function the order of C holds.

```c
type Order = enum { FIRST = SECOND - 1, SECOND = 5 }; // fine: `FIRST` is 4

type Loop = enum { A = B, B = A }; // error: cycle detected when evaluating `A`

int local() {
    type Inner = enum { ONE = TWO - 1, TWO = 2 }; // error: cannot find `TWO` in this scope
    return (int)ONE;
}
```

- `SECOND` has the type that it has inside the body, `int` here, as for a name above it.
- A value that needs itself is an error, at the first enumerator of the cycle: "cycle detected when evaluating `A`".
- In a block a name is in scope from its declaration on, as in C, so `TWO` is not found.
- C rejects `FIRST = SECOND - 1`, as `SECOND` is not declared yet. So no valid C changes its meaning: the rule only accepts what C rejects.
- Following C at module level was rejected. It would make enumerators the one module-level name that must be declared before it is used, a special case beside the rule for every other name, and a constant or a type can already name an enumerator below it.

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
- Storage class specifiers combine as in C23 (6.7.2). `thread_local` goes with `static` and `extern`, and `constexpr` with `static` and `register`. An `auto` goes with all others where it stands for the type, and with none where the type is written. Nothing else does, and none can be written twice. A qualifier can, as in `const const int n = 1;`, and so can `inline`. All of these are C23's rules:

  ```c
  constexpr constexpr int A = 1; // error: duplicate `constexpr` specifier
  extern constexpr int B = 1;    // error: cannot combine `constexpr` with `extern`
  auto constexpr int D = 1;      // error: cannot combine `constexpr` with `auto`

  int main() {
      constexpr auto C = 1;      // fine: `auto` stands for the type
      auto int copy = C;         // fine: the `auto` of C17, with no other specifier
      const const int n = copy;  // fine
      return n - C;
  }
  ```

  A wrong combination is one mistake. It is not known which of the specifiers is meant, so nothing else is said of what they ask for, and a use of the name is no second error:

  ```c
  constexpr extern int SIZE; // error: cannot combine `extern` with `constexpr`
                             // and not that a constant needs a value

  int main() {
      return SIZE;           // no second error
  }
  ```

  A `constexpr` function is C++'s and not C23's, and there `constexpr` is not a storage class. So `extern constexpr int f();` is not this error, but one that says that it is not implemented.
- Conditions accept what C accepts: a pointer, an optional or a number can be used directly in `if`, `while`, `!`, `&&` and `||`.
- `if` and `switch` can declare a variable in their condition, as in C2y (N3356): `if (int n = read(fd, buf); n > 0)` and `if (FILE*? f = open(path))`.
- `while` takes a declaration the same way: `while (int c = next(); c != end)` and `while (T*? p = next())`. Assignment is a statement, so the value that C assigns inside the condition needs somewhere to go. The declaration is evaluated before each iteration, as the condition is, and the variable is a new one each time. `do ... while (e);` does not take one: its condition comes after the body, where the variable would not be in scope.
- `loop { ... }` is an infinite loop, as in Rust. It says what `while (true)` and `for (;;)` say, which stay valid as they are C. `loop` is a keyword, so C that uses it as a name is rejected. The braces are required: `loop (n);` and `loop;` are expressions in C, and must not become loops.
- There is no comma operator, as `m[1, 2]` and `if (a, b)` are more often mistakes. The first and last parts of a `for` may be lists: `i++, j--`.
- There is no strict aliasing rule: pointers of different types may point to the same object, as with `-fno-strict-aliasing`.
- There is no `goto`. `defer` covers cleanup, and named `break` and `continue` cover nested loops. A label can only name a loop or a `switch`.
- Untagged unions stay in the language, for interop. They are C's: any member can be read, whichever was stored, and nothing checks it. A braced initializer gives exactly one member, and one that gives two is an error, where in C the last one wins.
- Bit-fields, `volatile`, `restrict` and `alignas` are kept as in C23, except that a value stored in a bit-field must fit. C drops the high bits silently. `x & 7` drops them on purpose.
- An integer that is stored in a bit-field is checked before it converts to the declared type:

```c
type Flags = struct { unsigned char level : 3; };

void put(Flags* f, int n) {
    f.level = n;                    // n = 256: check failed: the value does not fit in the bit-field
    f.level = n & 7;                // n = 256: stores 0
    f.level = (unsigned char)n;     // n = 256: stores 0, and n = 9 fails
}
```

  The same holds for an initializer, `+=`, `++` and `--`. The alternative was to convert first, in the order of C's steps, and to check the result. Then 9 stops the program and 256 is stored as 0, so whether a value that is too large is found depends on its low bits. A cast says that the low bits are meant.
- `const` is unchanged: everything is mutable unless declared `const`. It is placed as in C: `const char*` or `char const*` is a pointer to `const char`, and `char* const` is a `const` pointer.
- A `type` cannot name what is itself `const` or `volatile`: `type T = const int;` is an error, and `type T = const char*;` is not. These belong to the declaration of a variable, a parameter or a member, or to what a pointer or a slice points to, and a name would hide them from whoever reads `T x`.
- `static` is only for local variables, where it keeps C's meaning: the variable lives for the whole program and keeps its value between calls. It is not used for visibility. A declaration is private to its module when the module's `.clmi` leaves it out.
- `extern` declares a C symbol that has no header, such as a function written in assembly: `extern void context_switch(void* from, void* to);`. It is not needed for anything that comes from an `#include`. It works for variables too, such as a symbol defined by a linker script: `extern char __bss_start;`.

  An `extern` function cannot take or return a hidden type by value:

  ```c
  // lib.clmi
  type Buffer;

  extern void fill(Buffer buffer);               // fine, `lib.clm` knows what a `Buffer` is
  ```

  ```c
  // lib.clm
  type Buffer = struct { int[4] values; };
  ```

  ```c
  // main.clm
  module lib = #include "lib";

  extern int first(lib::Buffer buffer);          // error: the size of `Buffer` is not known
  extern void each(void(lib::Buffer)* visit);    // error: the size of `Buffer` is not known
  extern int count(lib::Buffer* buffer);         // fine
  ```

  ```
  error: the size of `Buffer` is not known
      ┌─ main.clm:3:18
    3 │  extern int first(lib::Buffer buffer);
      │                   ^^^^^^^^^^^ abstract type
      = note: only `lib.clm` knows its definition
      = help: use it behind a pointer: `Buffer*`
  ```

  A hidden type cannot be held by value anywhere else, so `first` could not be called or defined in `main.clm`, whatever a `Buffer` is. It is an error where it is written, and nothing outside the file is read for it. The same goes for the types of a `module s : Has = impl;` and of an application of a functor, if the module type does not say what they are.

  In a `.clmi` a type of the module itself is allowed, and in a module type every type is. The `.clm`, or the module that is given the module type, knows the type and is checked. If `lib.clm` had `type Buffer = int[4];`, the error would be there, as C passes no array by value.

  A value of size 0 cannot be passed either, as C has none:

  ```c
  type Empty = struct {};
  type Point = struct { int x; Empty mark; int y; };

  extern int take(int before, Empty empty, int after);    // error: has size 0
  extern void on(void(Empty)* call);                      // error: takes an `Empty`
  extern int show(Point point);                           // fine: 8 bytes, as in C
  extern void stop();                                     // fine: a result of `void` is C's own
  ```

  Standard C has no struct without members. Clang allows one and passes nothing for it, but in C++ it has size 1. If `take` is written in C++ and compiled for arm64 Linux, `empty` has a register of its own and `after` is in the next one. Clam would put `after` in the register of `empty`, so `take(1, {}, 2)` would get a wrong `after`. Nothing would report that. The value says nothing either, so no C function needs it.

  The same goes for an argument for `...`, as C++ steps over a byte or more for each value that it reads there and Clam puts none:

  ```c
  module stdio = #include "<stdio.h>";

  type Empty = struct {};

  void show(Empty empty) {
      stdio::printf(c"%d", empty, 1);    // error: cannot pass `Empty` to a variadic function
  }
  ```

  In the body of a functor, a `struct { elem::Key key; }` has size 0 for some arguments only. Then the error is at the application. The alternative was to reject every such struct in the body, but for most arguments it is one that C takes.

  C can also call a function that it gets a pointer to, however it gets there. So a function type counts too, behind a pointer or in a member:

  ```c
  type Node = struct { int id; void(int[4])* call; };

  extern void add(Node* node);       // error: leads to the member `call` of `Node`
  extern void remove(Node* node);    // the same mistake, which is reported once
  ```

  ```
  error: C cannot take or return an array by value
      ┌─ main.clm:3:17
    3 │  extern void add(Node* node);
      │                  ^^^^^ leads to the member `call` of `Node`, whose type is `void(int[4])*`
      = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
      = help: use a pointer: `void(int[4]*)*`
  ```

  The struct can be from another file, with a function that takes a type which that file hides:

  ```c
  // lib.clmi
  type Hidden;
  type Handle = struct { void(Hidden)* use; };

  extern void add(Handle* handle);               // fine, `lib.clm` knows what a `Hidden` is
  ```

  ```c
  // lib.clm
  type Hidden = int;
  ```

  ```c
  // main.clm
  module lib = #include "lib";

  extern void keep(lib::Handle* handle);         // error: the size of `Hidden` is not known
  ```

  ```
  error: the size of `Hidden` is not known
      ┌─ main.clm:3:18
    3 │  extern void keep(lib::Handle* handle);
      │                   ^^^^^^^^^^^^ leads to the member `use` of `lib::Handle`, whose type is `void(lib::Hidden)*`
      = note: only `lib.clm` knows its definition
  ```

  Here a `Hidden` is an `int`, so `keep` could work. But `main.clm` cannot know that it is no `int[4]`, which would go wrong in silence, and it would have to look into `lib.clm` to find out. There is no help, as `main.clm` cannot change `Handle`. A function that takes a `Handle*` can be declared in `lib.clmi`, as `add` is.

  What counts is the size, not how the type is written: a struct with only empty members is an error too. The alternative was to leave out such a parameter in the C, as Clang does. Then `take` would be declared with two parameters, which is not what it says.

  The alternative to the rule for hidden types was to accept `first` if a `Buffer` is something that C can pass, such as an `int`. To know that, the compiler has to follow the type through the files that define it, from one to the next and through functors, and to report one that leads back to itself. That took 1100 lines, for a function that nobody can call. It also made a program right or wrong by what `lib` hides, so `lib` could break its users by changing it.
- The initialiser of a module-level variable must be a constant expression, as in C. No code runs before `main` to initialise globals.
- `main` can take its arguments as a slice, `int main(char*[] args)`, or none. C's `argc` and `argv` are an error, since `argv` ends in a null pointer that its type would have to allow.
- `main` is a special case: it is the program's entry point and is exported under that name without an attribute. The program's root module is the file given to the compiler to build, which for a package is `src/main.clm`.

### The declarations of a function agree on what a caller sees

The declarations of one function in Clam agree on everything that a caller can see. What only the body can see belongs to the definition alone. This holds for several declarations in one file, for the declaration in a `.clmi` and the definition in its `.clm`, and for a member of a module type and the function of a module that has the module type. A C header keeps C's rules, so none of this applies to what it declares, except that a `restrict` on a parameter is in the type where every declaration has it (see "A function of a C header has the `restrict` that every declaration of it has").

| What is written | Rule |
|---|---|
| the types of the parameters and of the result | must agree, as before |
| `constexpr` and `extern` | must agree, as before |
| `restrict` on a parameter itself | must agree, as a part of the type, in one file; a module against its module type, and a `.clm` against its `.clmi`, can leave out one that the module type has |
| the name of a parameter | must agree, and be in every declaration or in none |
| `const` or `volatile` on a parameter itself | only means something in the definition: a warning in a declaration without a body and in a function type |
| `const`, `volatile` or `restrict` on the result itself | a warning wherever it is written, also in a function type |
| `noreturn`, `nodiscard` and `deprecated` | the first declaration has them, and a later one can leave them out (see "The first declaration has the attributes") |
| `inline` and `_Noreturn` | must agree, once they are implemented |

#### The names of the parameters agree

```c
int scale(int* restrict out, const int* in, int n); // what a caller can see

int scale(int* restrict out, const int* in, const int n) { // fine: `const int n` is about the body only
    *out = n * *in;
    return n;
}

int scale(int* out, const int* in, int n); // error: `restrict` is a part of the type
int scale(int* restrict dst, const int* in, int n); // error: the parameter is named `out` in the first declaration
int scale(int* restrict out, const int*, int n); // error: `in` has no name here
```

```
error: `scale` redeclared with a different type
    ┌─ scale.clm:8:5
  8 │  int scale(int* out, const int* in, int n); // error: `restrict` is a part of the type
    │      ^^^^^ previously declared as `int(int* restrict, const int*, int)`
error: `scale` redeclared with a different name for a parameter
    ┌─ scale.clm:9:25
  1 │  int scale(int* restrict out, const int* in, int n); // what a caller can see
    │                          --- first declared here
    ·
  9 │  int scale(int* restrict dst, const int* in, int n); // error: the parameter is named `out` in the first declaration
    │                          ^^^ named `out` in the first declaration
error: `scale` redeclared with a different name for a parameter
    ┌─ scale.clm:10:30
  1 │  int scale(int* restrict out, const int* in, int n); // what a caller can see
    │                                          -- first declared here
    ·
 10 │  int scale(int* restrict out, const int*, int n); // error: `in` has no name here
    │                               ^^^^^^^^^^ named `in` in the first declaration
```

Each later declaration is compared with the first. A caller relies on what it sees, and C ignores `restrict` and the names in a prototype, which lets a header hide a promise or tell another story than the definition. The `restrict` is a part of the type (see "`restrict` on a parameter is a part of the function type"), so a declaration without it has another type.

The `.clmi` is the caller's view, so it counts as the first declaration:

```c
// lib.clmi
int scale(int* restrict out, int n);
```

```c
// lib.clm
int scale(int* restrict dst, const int n) { // error: the `.clmi` names it `out`
    *dst = n;
    return n;
}
```

```
error: `scale` redeclared with a different name for a parameter
    ┌─ lib.clm:1:25
  1 │  int scale(int* restrict dst, const int n) { // error: the `.clmi` names it `out`
    │                          ^^^ named `out` in the first declaration
    = note: the first declaration is in the `.clmi`
```

The `.clmi` is the documentation, and what an editor shows. A parameter that is renamed in the `.clm` should show there too.

The `.clmi` is the module type of its `.clm`, so a function there can leave out a `restrict` that the `.clmi` has (see "A module's function can leave out a `restrict` that its module type has"). The declarations in the `.clm` itself still agree exactly with the first of them:

```c
// lib.clmi
int fill(int* restrict out, int n);
int twice(int* restrict out, int n);
```

```c
// lib.clm
int fill(int* out, int n) { // fine: a caller keeps the promise of the `.clmi`
    *out = n;
    return n;
}

int twice(int* out, int n); // fine: as `fill`

int twice(int* restrict out, int n) { // error: the first declaration in this file has no `restrict`
    *out = 2 * n;
    return n;
}
```

```
error: `twice` redeclared with a different type
    ┌─ lib.clm:8:5
  8 │  int twice(int* restrict out, int n) { // error: the first declaration in this file has no `restrict`
    │      ^^^^^ previously declared as `int(int*, int)`
```

#### A module type is the first declaration of its module's functions

A `.clmi` is the module type of its `.clm`. So a member of any module type and the function of a module that is checked against it are the same case, and follow the same rule: the member counts as the first declaration.

```c
module type Getter {
    int get(int* restrict out, int n); // what a caller of `viewed::get` sees
}

module type Plain {
    int get(int* out, int n); // no `restrict`
}

module counter {
    int get(int* restrict out, int count) { // named `count`, where `Getter` has `n`
        return *out + count;
    }
}

module loose {
    int get(int* out, int n) { // not `restrict`, where `Getter` has it
        return *out + n;
    }
}

module same {
    int get(int* restrict out, const int n) { // fine: `const int n` is about the body only
        return *out + n;
    }
}

module viewed : Getter = counter; // error: parameter 2 is `n` in the module type
module fine : Getter = same;
module relaxed : Getter = loose; // fine: a caller keeps the promise of `Getter`, which `loose` does not need
module dropped : Plain = same; // error: a caller of `dropped::get` need not keep the promise that `same::get` needs
```

```
error: `get` does not name its parameters as in the module type
    ┌─ getter.clm:27:26
 27 │  module viewed : Getter = counter; // error: parameter 2 is `n` in the module type
    │                           ^^^^^^^ parameter 2 is `n` in the module type, and `count` in the module
error: `get` does not have the type that the module type gives it
    ┌─ getter.clm:30:26
 30 │  module dropped : Plain = same; // error: a caller of `dropped::get` need not keep the promise that `same::get` needs
    │                           ^^^^ expected `int(int*, int)`, found `int(int* restrict, int)`
```

This holds wherever a module is checked against a module type: `module m : Getter = a;`, `module m : Getter { ... }`, `module m : Getter;` in a `.clmi`, and the argument of a functor whose parameter has the module type. The error is where the module is given the module type, as for a type that differs. A caller of `viewed::get` sees only `Getter`, as a caller of a `.clm` sees only its `.clmi`, and two rules for one case would be a trap. A module of a C header is compared by the types alone, as any of its declarations is. Such a type has a `restrict` on a parameter where every declaration of the function has it.

Only the interfaces are compared: the names and the types are in the interface of each function, so this needs no body of another module.

#### A module's function can leave out a `restrict` that its module type has

Decided (2027-01-01). A function of a module matches a member of its module type that has a `restrict` on a parameter where the function has none: `relaxed` above. The other way, a member without the `restrict` and a function with it, is an error: `dropped` above. It is the rule of a conversion of a pointer to a function (see "A pointer to a function gains a `restrict` wherever a coercion applies"), with the member as the type that is converted to.

It holds wherever a module is matched against a module type: `module m : S = a;`, `module m : S { ... }`, the argument of a functor, `module m : S;` in a `.clmi`, and a `.clm` against its `.clmi` (see "The names of the parameters agree"). Two declarations of one function in one file still agree exactly (see "The names of the parameters agree"). So do the members of two module types that must be the same, as a module type inside each of the two that are compared.

It is what makes one module type match `memcpy` on every system. glibc declares it with `restrict` and marks its pointers as non-null, and Apple's Libc does neither:

```c
// string.h, as Apple's Libc declares `memcpy`
#include <stddef.h>

void *memcpy(void *dst, const void *src, size_t n);
void *memmove(void *restrict dst, const void *restrict src, size_t n);
```

```c
// copy.clm
module type Copier {
    void*? memcpy(void* restrict dst, const void* restrict src, size_t n);
}

module type Mover { void*? memmove(void*? dst, const void*? src, size_t n); }

module string : Copier = #include "string.h"; // fine: `memcpy` has no `restrict` here, as in Apple's Libc
module moving : Mover = #include "string.h"; // error: `memmove` has the `restrict`, which `Mover` does not give it

void fill(char* to, const char* from) {
    string::memcpy(to, from, 8); // a caller of `string::memcpy` keeps the promise of `Copier`
}
```

```
error: `memmove` does not have the type that the module type gives it
    ┌─ copy.clm:8:25
  8 │  module moving : Mover = #include "string.h"; // error: `memmove` has the `restrict`, which `Mover` does not give it
    │                          ^^^^^^^^^^^^^^^^^^^ expected `void*?(void*?, const void*?, unsigned long)`, found `void*?(void*? restrict, const void*? restrict, unsigned long)`
```

With glibc's `<string.h>`, `memcpy` has the type of `Copier` itself, so `module libc : Copier = #include "<string.h>";` is fine on both.

A caller of `string::memcpy` sees only `Copier`, and keeps its promise, which the function does not need. The other way, a caller of `moving::memmove` could pass two pointers that overlap, which `memmove` of this header forbids.

A null, an alignment, a result and a function in a parameter follow the same rule (see "A pointer to a function can be used as one of a supertype"). What is behind a second pointer is compared exactly (see "Behind a second pointer the types are the same").

Alternatives not taken:

- Exact match, which was the rule before. No member with `restrict` is then matched by `memcpy` both on glibc and on Apple's Libc, and no member without it either, so a portable module type cannot list `memcpy`.
- A looser rule for a `.clmi` than for other module types, or the other way. A `.clmi` is a module type, and two rules for one case would be a trap.
- Loosening the redeclarations in one file too. Both declarations are written by the same person in one place, and a difference there is a mistake, not a system that differs.

#### `const` on a parameter belongs to the definition

In the `.clm` above, `const int n` is accepted against `int n` in the `.clmi`. It says that the body does not assign to its copy of the argument, which is nothing that a caller can see. It is like `mut x` in Rust, where a trait's implementation may write `fn f(mut x: i32)` for `fn f(x: i32)`. Written in a declaration without a body, it is a warning:

```c
int count(const int n); // warning: `const` has no effect without a body
const int twice(int n); // warning: `const` on the result has no effect

int count(const int n) { return n; } // fine: the body cannot assign to `n`
int twice(int n) { return 2 * n; }
```

```
warning: `const` on a parameter has no effect in a declaration without a body
    ┌─ warn.clm:1:11
  1 │  int count(const int n); // warning: `const` has no effect without a body
    │            ^^^^^ only the body can see this
warning: `const` on the result of a function has no effect
    ┌─ warn.clm:2:1
  2 │  const int twice(int n); // warning: `const` on the result has no effect
    │  ^^^^^ the result is a value, not a place
```

This holds for a declaration in a `.clmi`, in a module type and with `extern`. A qualifier of the elements of an array counts as one of the array, as for a variable: `const int[4] xs` is `const`. One that is about what a pointer points to, as in `const int* p`, is something that a caller sees, and is part of the type.

A qualifier on the result itself means nothing, as in C, where clang warns of it with `-Wignored-qualifiers`: the caller gets a value, which is in no place. Both are legitimate but pointless, which is a warning ("Errors and warnings").

A function type has no body, so the same holds for it, with a message of its own for a parameter:

```c
int call(void(const int)* cb, const int(int)* f) { // a warning for each `const`
    cb(1);
    return f(2);
}

int read(int(const int*)* reader, int n) { // fine: `const int*` is about what the pointer points to
    return reader(&n);
}
```

```
warning: `const` on a parameter of a function type has no effect
    ┌─ fn_types.clm:1:15
  1 │  int call(void(const int)* cb, const int(int)* f) { // a warning for each `const`
    │                ^^^^^ a function type has no body
warning: `const` on the result of a function has no effect
    ┌─ fn_types.clm:1:31
  1 │  int call(void(const int)* cb, const int(int)* f) { // a warning for each `const`
    │                                ^^^^^ the result is a value, not a place
```

#### Alternatives

- Strict on every row, with `const int n` in every declaration. Then the `.clmi` has to say what the body does with its copy, and an edit to the body changes the interface.
- C's rule: the declarations are "compatible", and the names and the qualifiers of a parameter itself do not count (C23 6.2.7, 6.7.7.4).
- To compare a module with its module type by the types alone, as OCaml does for a parameter without a label. Then a `.clmi` and any other module type, which are one thing, would follow two rules.
- To start strict and loosen later is the safe direction. The row for `const` on a parameter can still become "must agree", which only turns a warning into an error.

### Attributes

Clam has the attributes of C23 (6.7.13), with the meaning that they have there:

```c
module stdio = #include "<stdio.h>";
module stdlib = #include "<stdlib.h>";

[[noreturn]] void fail(const char* message) {
    stdio::puts(message);
    stdlib::exit(1);               // fine: the header says that `exit` does not return
}

[[nodiscard("the lock may be taken")]] bool lock(int id) {
    return id > 0;
}

[[deprecated("use `lock`")]] bool try_lock(int id) {
    return lock(id);
}

int checked(int id) {
    if (lock(id)) {
        return id;
    }
    fail(c"no lock");              // fine: no `return` is missing, as `fail` does not return
}

int main() {
    lock(1);                       // warning: unused return value of `lock` that must be used
                                   //   note: the lock may be taken
    (void)lock(1);                 // fine: the cast says that it is meant
    bool taken = try_lock(1);      // warning: use of deprecated function `try_lock`
                                   //   note: use `lock`
    return taken ? checked(1) - 1 : 1;
}
```

| Attribute | What Clam does |
|---|---|
| `deprecated`, `deprecated("text")` | a warning at each use of the name |
| `nodiscard`, `nodiscard("text")` | a warning where the result of a call is ignored |
| `noreturn` | what follows a call is not reachable, and the function must not return |
| `unsequenced`, `reproducible` | nothing: they are a promise to an optimizer |
| `maybe_unused` | nothing, as Clam does not warn of what is unused |
| `fallthrough` | see "Switch" |

The checker gives these warnings, and not clang. So `-fsyntax-only` and the editor have them too, and they name what the program names. Of these attributes only `noreturn` is written in the C, and only for an `extern` function, which a file of C defines. A function of Clam has been checked, and a module type can leave the attribute out, so that two files of C would declare one function in two ways. The C keeps the result of most calls in a variable of its own, so clang would find none of them ignored.

#### An attribute that Clam does not know is an error

```c
[[nodiscrad]] extern int a();      // error: cannot find attribute `nodiscrad`
[[gnu::packed]] type P = struct {  // error: cannot find attribute `gnu::packed`
    char tag;
    int n;
};
```

C23 says to ignore an attribute that a compiler does not know. Then a typo goes unnoticed, and `P` has 8 bytes where GCC and clang give it 5. C text would have another meaning here, without a word. An attribute with a prefix is never known, as no one decided what it does in Clam. What a C header says is not concerned: clang reads it.

`[[__nodiscard__]]` is `[[nodiscard]]`, and `[[_Noreturn]]` is `[[noreturn]]`, as in C23.

#### An attribute stands where it means something

An attribute is written before the declaration, after the name of an enumerator, or before a label. Each fits only some of them, as in C23:

```c
type Color = enum {
    RED,
    PINK [[deprecated("use `RED`")]], // fine: after the name, as in C23
};

[[nodiscard]] type Error = struct { int code; }; // fine: of a type that is its own

[[nodiscard]] type Count = int;    // error: misplaced `nodiscard` attribute
                                   //   it would mark every `int`
[[noreturn]] int limit = 3;        // error: misplaced `noreturn` attribute
[[nodiscard(3)]] extern int b();   // error: invalid argument of `nodiscard`
[[noreturn("x")]] extern void c(); // error: `noreturn` takes no arguments
[[nodiscard]] extern void d();     // warning: `nodiscard` has no effect on a function that returns `void`
[[nodiscard, nodiscard]] extern int e(); // warning: duplicate `nodiscard` attribute
[[unsequenced]] extern int f(int n); // error: misplaced `unsequenced` attribute
extern int g(int n) [[unsequenced]]; // fine: it is about the type of the function
```

- C23 has `struct [[nodiscard]] error { ... }`, between the keyword and the tag. Clam has no tags, and the name is that of `type`, so the attribute is before `type`.
- C23 allows an attribute twice, and it is pointless, so it is a warning.
- C23 also allows `int x [[deprecated]] = 1;`. It is an error that says to write the attribute before the type. In `int x [[deprecated]], y;` it is about `x` only, and two declarations say that better.

#### A module can be deprecated

```c
[[deprecated("use `fast`")]] module slow {
    int twice(int n) {
        return n + n;
    }
}

module fast {
    int twice(int n) {
        return 2 * n;
    }
}

module chosen = slow;              // warning: use of deprecated module `slow`

int main() {
    int a = slow::twice(1);        // warning: use of deprecated module `slow`
    return a + chosen::twice(1) - 4; // fine: `chosen` is not deprecated
}
```

C23 has no modules, and OCaml has `[@@deprecated]` on a module, a functor and a module type, and warns as here. `nodiscard` and `noreturn` mean nothing for a module and are errors.

A `using` gives a name of a module, and is no use of what it names. It is one of the module that it takes the name from:

```c
[[deprecated]] module slow {
    int twice(int n) {
        return n + n;
    }

    [[deprecated]] int thrice(int n) {
        return n + n + n;
    }
}

using slow::{thrice};              // warning: use of deprecated module `slow`

int main() {
    return thrice(1) - 3;          // warning: use of deprecated function `thrice`
}
```

Otherwise each use of `thrice` would be reported twice, as the `using` is only there for them.

#### A value for a deprecated member is a use of it

```c
type Pair = struct {
    int first;
    [[deprecated]] int second;
};

int main() {
    Pair named = { .first = 1, .second = 2 }; // warning: use of deprecated member `second`
    Pair by_place = { 1, 2 };      // warning: the same one, at the `2`
    return named.first - by_place.first;
}
```

Clang warns of both. If only the first were a use, leaving out the names would be a way to get rid of the warning.

#### What is deprecated can use what is deprecated

```c
[[deprecated]] int before(int n) {
    return n;
}

[[deprecated]] int before_too(int n) {
    return before(n);              // fine: this function is old as well
}

int now(int n) {
    return before(n);              // warning: use of deprecated function `before`
}
```

C23 recommends it, and clang does it. The warning is for code that stays, and not for what goes away together.

#### A result is ignored where nothing can use it

```c
[[nodiscard]] type Error = struct {
    int code;
};

Error save(int n) {
    return { n };
}

[[nodiscard]] int next() {
    return 3;
}

int main() {
    save(1);                       // warning: unused `Error` that must be used
    Error e = save(2);             // fine, also if nothing reads `e`
    next() > 1 ? next() : 0;       // warning for the second call: the first one is used
    (long)next();                  // warning: the cast only hands the result on
    (void)next();                  // fine: this one says that it is meant
    for (next(); e.code < 2; next()) { // warning for the first and the last one
        e.code++;
    }
    int()* f = next;
    f();                           // fine: a pointer to a function has no attributes
    Error(int)* g = save;
    g(1);                          // warning: unused `Error` that must be used
    return 0;
}
```

The mark of a type goes where the type goes, and that of a function belongs to the name, as in C23. So a call through a pointer is only warned of for its type.

Clang warns of a cast too, as of `(long)next();`. Only one to `void` says that the result is not wanted.

#### A `noreturn` function does not return

C has undefined behaviour if it does, and only recommends a warning. In Clam it is an error:

```c
module stdlib = #include "<stdlib.h>";

[[noreturn]] void stop(int code) {
    if (code > 0) {
        stdlib::exit(code);
    }
}                                  // error: `noreturn` function `stop` can return
                                   //   the end of the function can be reached

[[noreturn]] int leave(int code) {
    return code;                   // error: `return` in the `noreturn` function `leave`
}

int pick(int n) {
    void(int)* p = stdlib::exit;
    if (n > 0) {
        return n;
    }
    p(1);
}                                  // error: missing `return` in a function that returns `int`
```

- What a call never comes back from is not reachable. That counts for the missing `return`, for a variable with no value yet, for a pointer that may be null, and for a `case` that falls through. It is the same as after a `return`, except that nothing deferred runs, as for `exit`.
- `a && stop(1)` may go on, as `stop` is not always called.
- `noreturn` is no part of the type of a function in C23. So `p(1)` returns, for all that the compiler knows.
- A `return` is an error also where it cannot be reached, as it can only be a mistake.
- `noreturn` functions of a C header count, however the header writes it: `[[noreturn]]`, `_Noreturn` or `__attribute__((noreturn))`. Without that, `fail` above could not be written. We trust the header, as for everything else that it says.

#### The first declaration has the attributes

```c
[[nodiscard]] int next();
[[noreturn]] void stop();
int reset();

int next() {                       // fine: it is `nodiscard`, as the first declaration says so
    return 3;
}

void stop() {                      // fine, and it must not return
    loop {
    }
}

[[nodiscard]] int reset() {        // error: `reset` redeclared with a new `nodiscard` attribute
    return 0;                      //   write it on the first declaration
}
```

The `.clmi` is the first declaration for its `.clm`, as it is for the names of the parameters. So the attributes of the `.clmi` hold in the `.clm` too, and one that only the `.clm` has is an error:

```c
// lib.clmi
[[noreturn]] void stop();
int reset();
```

```c
// lib.clm
void stop() {                      // fine, and it must not return
    loop {
    }
}

[[nodiscard]] int reset() {        // error: `reset` redeclared with a new `nodiscard` attribute
    return 0;                      //   note: the first declaration is in the `.clmi`
}
```

- C23 has this rule for `noreturn`. For `nodiscard` and `deprecated` it lets any later declaration add the attribute, and it counts from there. In Clam a name can be used above its declaration, so "from there" means nothing. And no other file would see an attribute of the `.clm`: whoever wrote it would believe that callers are warned.
- `maybe_unused`, `unsequenced` and `reproducible` are not compared, as they have no effect.
- Two modules can both declare one function of C. If only one of them says `noreturn`, one of the two is wrong, and it is an error: ``` `quit` is declared `extern` with and without `noreturn` ```. C23 makes it undefined behaviour.

#### A caller sees the attributes of the module type

```c
module type Plain {
    int next();
}

module type Careful {
    [[nodiscard]] int next();
}

module type Stops {
    [[noreturn]] void stop();
}

module a {
    [[deprecated]] int next() {
        return 1;
    }

    void stop() {
    }
}

module plain : Plain = a;          // warning: the module type hides that `next` is deprecated
module careful : Careful {
    int next() {                   // fine: what `Careful` says is for the callers
        return 2;
    }
}
module stops : Stops = a;          // error: `stop` is `noreturn` in the module type

int main() {
    plain::next();                 // fine: `Plain` says nothing
    careful::next();               // warning: unused return value of `next` that must be used
    return 0;
}
```

- A caller relies on `noreturn`, so the function must have it. A function that has it also matches a member without it, and then a caller only sees a function that may return.
- `deprecated` and `nodiscard` are for the reader of a module type, so the two sides need not agree. This is how `[@@deprecated]` works in OCaml.
- An abstract type of a module type can be `nodiscard` too. In a functor it is a value, which can be ignored:

  ```c
  module type Save {
      [[nodiscard]] type Error;      // fine: an abstract type is a type of its own
      Error save();
  }

  module disk {
      type Error = struct {          // fine: it need not be `nodiscard` itself
          int code;
      };

      Error save() {
          return { 1 };
      }
  }

  module twice(elem : Save) {
      void run() {
          elem::save();              // warning: unused `Error` that must be used
          disk::save();              // fine: `disk` says nothing
      }
  }

  module t = twice(disk);
  ```
- OCaml also warns at `plain`, where the mark gets lost. We do the same for `deprecated`: otherwise a second name for a module silences the warning for everyone. It counts for the argument of a functor too. There is no such warning for `nodiscard`, as a general module type such as `Plain` cannot say it for all its modules.

#### What a C header says counts too

```c
// queue.h
struct [[nodiscard]] status { int code; };
struct status push(int n);
__attribute__((warn_unused_result)) int pop(void);
```

```c
// main.clm
module queue = #include "queue.h";

int main() {
    queue::push(1);                // warning: unused `struct status` that must be used
    queue::pop();                  // warning: unused return value of `pop` that must be used
    (void)queue::pop();            // fine
    return 0;
}
```

- `warn_unused_result` is what `nodiscard` was called before C23, and clang treats the two as one.
- glibc marks `read`, `write`, `system` and many others only if `_FORTIFY_SOURCE` is defined. Clam does not define it, so a program gets no warning for these. Of the common functions only `realloc` has the mark without it.

Alternatives for all of this:

- To pass the attributes through to the C and show what clang says. It finds no ignored result, as above, and there is no C with `-fsyntax-only`.
- To ignore what we do not know, as C23 does, with a warning. `gnu::packed` changes the layout, so this is not only about a typo.
- `noreturn` as a part of the function type, or a type without values such as `!` in Rust. It would catch a wrong pointer as well, but C23 has neither, and each function type would exist twice.

## Defer

`defer` follows the C defer technical specification: block scoped, runs in reverse order at scope exit, reads variables when it runs, and its body cannot jump out. Where a question about it comes up, the specification answers it.

- It is a rewrite. Each exit from the block has the deferred statements written before it, and `return e;` keeps the value of `e` first. The checks on null and on variables with no value follow from that, with no rules of their own. Only names are not rewritten: they are those at the `defer`, so an inner variable of the same name is not captured.
- An error in a deferred statement is shown at the statement, once, with the exit where it happens if that is the reason for it. A warning is shown only if every exit has it: `defer use(p ?? q);` is useful if `p` can be null at one of them.
- `if (f) defer fclose(f);` runs at once, as in C, since the body of an `if` is a block. It is accepted with a warning: it is an easy mistake where `f` is an optional. `defer if (f) fclose(f);` is what is usually meant.

## Error handling

Error handling is result style: errors are values, a function that can fail says so in its return type, and there is a short form for propagating an error to the caller, which runs deferred statements. The short form is `try f()`, and ignoring an error is an error. The details are not designed yet.

## Building

There are two programs. `clamc` is the compiler: it turns one module into C, and starts no other program. `clam` builds a program: it finds the modules from the root's includes, writes a ninja file and runs ninja. Each module has two steps, `clamc` and then `clang`. Modules are compiled in parallel and, after a change, only those that read what changed. If the C of a module stays as it was, `clang` is not run on it. A module that applies functors has a second C file, `main.functors.c` beside `main.c`, with the code of its applications. That changes with every line that moves in the file of the functor, and `main.c` does not. `clam check` only does the first step of each module, which finds every error in the Clam code.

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

`clam` gives `clang` what the environment's `CFLAGS` has, after its own flags, when it compiles and when it links, as `make` does. So a program can be built with the sanitizers of the C compiler:

```c
// main.clm
int main() {
    int[2] numbers = { 1, 2 };
    int* p = &numbers[0];
    return p[2]; // past the end of `numbers`
}
```

`clam run main.clm` exits with 0 and says nothing. `CFLAGS=-fsanitize=address clam run main.clm` compiles it again and stops it there, as shortened here:

```
==4164427==ERROR: AddressSanitizer: stack-buffer-overflow on address 0xfbfff4ef0028 ...
    #0 0xaaaaaaaa130c in clam_main_fad58de7_main main.clm:4
```

- `CFLAGS` is split at blanks, with no quoting, as `make` splits it.
- The flags are in the command lines of the ninja file, so a change to `CFLAGS` compiles every module again.
- They come after those of `clam`, so `-O2` replaces its `-O0`. They can also add a warning that `clam`'s C does not pass, and as its warnings are errors, that build then fails.
- The tests are run this way in CI, with `-fsanitize=address,undefined`. That also reports a call of a function through a pointer of another type. Before this, a script put a `cc` of its own on the `PATH` for them, which dune could not see.

A flag of `clam` that it passes on, as `-Xcc` would be, was not taken: `CFLAGS` is what C build tools already read, and it reaches every `clang` of a build without a change to the commands that start it.

`CLAM_CC` names the C compiler to use instead of `clang`:

```
clam run main.clm                                # `clang` on the PATH
CLAM_CC=clang-22 clam run main.clm               # another one, by its name on the PATH
CLAM_CC=/opt/llvm/bin/clang clam run main.clm    # or by its path
CLAM_CC='clang -O2' clam run main.clm            # error: `clang -O2`, which `CLAM_CC` asks for, is not on the PATH
```

- It compiles and links the C, and `clamc` and the language server ask it where C headers are. What reads the headers, and finds warnings in the C, is still the libclang that Clam was built with.
- It is one name or one path, and can have a space in it. Options go in `CFLAGS`. A relative path is from the directory where `clam` is started.
- If it is not set, or is empty, it is `clang`.
- Another one runs every step again, also those of `clamc`, as it can look for headers in other directories.
- **Only clang is officially supported for now. `CLAM_CC` can name another compiler, such as GCC, but it is not tested and may not work.** Nothing checks which one it is. The headers are read as clang reads them, and the C has pragmas and options of clang, so another compiler can see another type in a header, or stop at an option.

`CC` was not taken: many systems and build tools set it to GCC, for the C of other projects.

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

## Standard library

The standard library is a set of Clam modules in a directory `std` that is installed with the compiler. A program includes one as `#include "<std/NAME>"`, as it would any other module.

It is a layer over libc. Its functions take slices and optionals, and call the C library underneath. C headers stay available beside it, so a program reaches what the library does not cover with `#include "<stdio.h>"`, as it does now.

- A library of its own, which makes system calls on each target as Zig's does, was not taken. Every platform with a C compiler has a libc, and Clam reaches it already. Writing the calls again for each target is a great deal of work for nothing that a C programmer would miss.
- A thin set of wrappers, which gives libc's functions again with slices in their parameters, was not taken either. It adds too little over including the header.

### Where a name in angle brackets is found

`"<name>"` is looked for as C's `<name>` is. The `-I` directories come first, in the order given, and then a directory that depends on the kind of file. The first file that is found is taken.

| Include | After the `-I` directories |
|---|---|
| `"<geo.h>"`, a C header | the directories of the C compiler, which `clang -E -v` lists |
| `"<shapes>"`, a module | the `std` directory of the compiler |

```
/opt/geo/geo.h
/opt/geo/shapes.clm
src/main.clm
```
```c
// /opt/geo/geo.h
int geo_area(int w, int h);
```
```c
// /opt/geo/shapes.clm
int square(int side) { return side * side; }
```
```c
// src/main.clm, compiled with `-I /opt/geo`
module geo = #include "<geo.h>";       // `/opt/geo/geo.h`
module shapes = #include "<shapes>";   // `/opt/geo/shapes.clm`

int main() {
    return geo::geo_area(2, 3) - shapes::square(2) - 2;
}
```

- C headers and modules share one list of `-I` directories. The extension says which kind of file a name is, so a header never hides a module, nor a module a header. A library that has both `.h` files and modules needs one flag.
- A `-I` directory comes before `std`, so it can hide a module of the standard library, as in C it can hide a system header.
- A name in quotes is looked for only beside the including file. In C, `"shapes.h"` is looked for in the `<>` directories when it is not there. Clam does not do that, so that `#include "shapes"` in `src/main.clm` is an error when `src/shapes.clm` is missing, and does not take `/opt/geo/shapes.clm` instead.
- The alternative was a flag of its own for modules. A program that uses both would then need two flags, which say the same thing.

## Compile time

- Constant evaluation is C23 `constexpr`, with `constexpr` functions added as in C++.
- The target and build flags are exposed as constants in a built-in `target` module, resolved before anything else.

### `constexpr` functions

A function marked `constexpr` can be called where a constant is needed, when its arguments are constants. The call is then run at compile time. It is still an ordinary function, and can be called at run time with any arguments.

Not implemented yet:

- A call in a type, or in the initializer of a `constexpr` constant, of a function that uses a function of a module that has a module type as a value, as `is_given(own::abs)` for `module own : Absolute = stdlib;`.
- `static_assert`.

An example in this section that shows one of these says so.

```c
constexpr size_t rows(size_t n) {
    size_t total = 0;
    for (size_t i = 0; i < n; i++) total += i + 1;
    return total;
}

size_t columns(size_t n) { return n + 1; }

int[rows(3)] cells = {};    // fine: `rows(3)` runs at compile time, and this is an `int[6]`
int[columns(3)] other = {}; // error: cannot call non-`constexpr` function `columns` in a constant expression

size_t count(size_t k) {
    return rows(k);         // fine: an ordinary call, at run time
}
```

- Only a function marked `constexpr` runs at compile time. The mark is part of its declaration, so a `.clmi` shows it, and a user of the module knows that the function can be used in a constant.
- Its body is checked against the mark where it is written, once. It can call only `constexpr` functions: `printf` in it is an error there, ``cannot call non-`constexpr` function `printf` in a `constexpr` function``, and not at some call that reaches it. So a change to the body of a function that is not `constexpr` never breaks a constant elsewhere.
- A call is run at compile time where a constant expression is needed, as in C++: an array length, a `case` label, a `static_assert`, the initializer of a `constexpr` variable or of a module's variable. Elsewhere it is an ordinary call.
- A call that a check would stop at run time, such as an overflow or an index out of bounds, is an error where it is run at compile time: `evaluation of the length of an array failed`. This is the rule that already holds for `x / 0`.
- C23 rejects `constexpr` on a function, so no C program changes its meaning.

A parameter is never a constant in the body, also while the call runs at compile time. The function is compiled once, and must work for a run-time argument too:

```c
constexpr size_t rows(size_t n) {
    int[n] scratch = {};    // error: attempt to use a non-constant value in the length of an array
    return scratch.len;
}
```

This is C++'s rule. It keeps every function checked once, for every argument, and the types in its body are written out.

The alternatives were these:

- **Any function, with no mark**, as in D and Zig. The compiler would try every call where a constant is needed. Nothing would say which functions can be used so, a library that changes a body could break its users, and every body would be a candidate to be needed by other modules.
- **Parameters that are constant at every call**, as Zig's `comptime` parameters and C++'s template parameters. The body could then use `int[n]`, with a copy of the function for each value. Checking that body once for every `n` means comparing expressions, as dependent types do. Checking each copy means errors at each use, in a body that was already accepted. These are the two ways that "No constant depends on the parameter" rejects for functors. Such parameters can be added later without changing what `constexpr` functions mean.
- **Types as values computed at compile time**, as in Zig. This would replace type parameters and much of what functors do, and the signature of a functor would no longer be a bound that is checked once.

#### A `constexpr` function of an interface is defined there

A `.clmi` has no code, with this one exception: a `constexpr` function that it declares, it defines. The `.clm` inherits it, as it inherits a type that the `.clmi` defines, and does not write it again.

```c
// table.clmi
constexpr size_t rows(size_t n) { return n * 2; }
size_t columns(size_t n);
```
```c
// table.clm
size_t columns(size_t n) { return rows(n) + 1; } // `rows` is from `table.clmi`
```
```c
// main.clm
module table = #include "table";

int[table::rows(4)] cells = {}; // fine: `int[8]`, from the body in `table.clmi`

int main() { return (int)table::columns(1) - 3; }
```

- `constexpr size_t rows(size_t n);` in a `.clmi`, with no body, is an error: `` `constexpr` function declared without a body in an interface ``, with the help ``define it here, as other modules run it at compile time``.
- Writing `rows` again in `table.clm` is an error: `` `rows` is already defined by the module's interface ``.
- The body can call only what the interface can name, as anything in an interface: its own `constexpr` functions and those of the interfaces that it includes. So the functions that a constant runs at compile time are all in interfaces.
- A module with no `.clmi` needs nothing, as the whole file is its interface. Its functions can use all that the file has, also what the user cannot name, such as the modules that it includes:

```c
// low.clm
constexpr int divide(int a, int b) { return a / b; }
```
```c
// cells.clm
module low = #include "low";

type Size = struct {
    int rows;
    int columns;
};

constexpr int TWO = 2;

constexpr int count(Size s) { return low::divide(s.rows * s.columns, TWO); }
constexpr int part(int n) { return low::divide(12, n); }
```
```c
// main.clm
module cells = #include "cells";

int[cells::count({ 2, 3 })] xs = {}; // fine: an `int[3]`
int whole = cells::part(0);          // error: evaluation of the initializer of a module-level variable failed

int main() { return (int)xs[..].len - 3; }
```

- An evaluation that fails in another module is an error of the file that needs the constant, at the call in that file. The body is right for other arguments, and its author may not be the one who can change the call. A note says where it stopped: ``in `divide`, at low.clm:1:45: this divides by zero``.
- An error in the body itself is reported in its own file, once. Nothing more is said about a call of it.

This keeps the rule that every phase before `mono` sees only the interfaces of other modules. A change to the body changes the interface, so the modules that include it are checked again, which they have to be, as their constants may change.

C++ does the same. A `constexpr` function is `inline`, and so has to be defined in each file that uses it ([dcl.constexpr], [basic.def.odr]), and a call of one that is not defined yet is not a constant expression ([expr.const]). In practice it is in the header, and with C++20 modules in the interface of the module.

The alternatives were these:

- **The body in the `.clm`**, which the compiler reads when another module needs it. The interface would hide it, but checking `main` would read `table.clm`, and `main` would be checked again when anything in `table.clm` changes. Only `mono` reads implementations now, for generic functions and functors.
- **No compile-time calls across modules.** A library, the standard library too, could then offer no `constexpr` functions.

#### What a `constexpr` body can do

A `constexpr` body can do what C++20 allows, except allocate: locals, loops, `if` and `switch`, structs, arrays and slices, and pointers into what the evaluation itself made.

```c
constexpr int sum(int[] xs) {
    int total = 0;
    for (size_t i = 0; i < xs.len; i++) total += xs[i];
    return total;
}

constexpr int triangle(int n) {
    int[16] values = {};
    for (int i = 0; i < n; i++) values[i] = i + 1;
    return sum(values[..n]); // fine: a slice of a local array of the evaluation
}

int[triangle(3)] cells = {}; // fine: `int[6]`
int[triangle(20)] more = {}; // error: evaluation of the length of an array failed, as `values[16]` is out of bounds

int calls = 0;

constexpr int next() {
    return calls + 1;        // error: `constexpr` functions cannot refer to the variables of a module
}
```

- An evaluation takes at most 1048576 steps, as in clang, so that a loop that never ends stops the compiler. `-fconstexpr-steps=N` changes the limit. More steps are an error: `evaluation of the length of an array failed`, with ``it takes more than 1048576 steps`` and the help ``raise the limit with `-fconstexpr-steps=N` ``.
- An evaluation nests at most 512 calls, as clang's `-fconstexpr-depth=N` does by default, so that a recursion that never ends stops the compiler before its stack is full. `-fconstexpr-depth=N` changes the limit. More are an error: `evaluation of the initializer of a module-level variable failed`, with ``it nests more than 512 calls`` and the help ``raise the limit with `-fconstexpr-depth=N` ``. If a raised limit lets the compiler's stack fill before it is reached, that is the same error, with the note `the stack of the compiler is full before the limit on calls`. The step limit alone does not do this: a recursion takes few steps for each call, and the stack is full long before a million steps.

```c
constexpr int depth(int n) {
    if (n == 0) {
        return 0;
    }
    return 1 + depth(n - 1);
}

int fine = depth(500); // fine: 501 calls nested, the last with `n` of 0
int deep = depth(600); // error: evaluation of the initializer of a module-level variable failed, as it nests more than 512 calls
```

- A pointer or a slice can point into the locals of the evaluation, as `values[..n]` does. A constant that is the result cannot: what it points to does not exist after compilation. A module's variable initialized so is an error, `` a constant cannot point to memory of its evaluation ``.
- A body can use the module's `constexpr` constants, but not its variables, whose values change while the program runs. This is Rust's rule for statics.
- Nothing is allocated. `malloc` is not `constexpr`. C++20 allows memory that is allocated and freed within one evaluation, and that can be added once the standard library has an allocator.

The alternative was values only, without pointers. The evaluator would be simpler, but a helper could not take a slice, as a slice is a pointer, and would have to take an array of a fixed size.

A call through a pointer to a function is allowed in a body, as C++20 allows it. Which function it calls is only known when it runs, so it is checked when an evaluation reaches it:

```c
int plain(int n) { return n; }

constexpr int twice(int n) { return 2 * n; }

constexpr int apply(int(int)* f, int n) {
    return f(n);              // fine: checked when it runs
}

int four = apply(twice, 2);   // fine: `twice` is `constexpr`
int one = apply(plain, 1);    // error: cannot call non-`constexpr` function `plain` in a constant expression
```

This is the one way in which a body that is accepted can fail for a function that is not `constexpr`, and the function is named by the caller, in the constant. Rejecting calls through pointers would forbid callbacks, which C++ allows since C++20.

An evaluation never compares two pointers to functions with `==` or `!=`, also when both are one function. A pointer to a function compared with a null pointer is evaluated, as a function is never null:

`lib.clmi`:

```c
module type Ord { int compare(int a, int b); }

module ints : Ord;

module s : Ord; // which module `s` is, only `lib.clm` says
```

`lib.clm`:

```c
module ints {
    int compare(int a, int b) { return a - b; }
}

module s = ints; // `lib::s::compare` is `lib::ints::compare`
```

`main.clm`:

```c
module lib = #include "lib";

int local(int a, int b) { return b - a; }

constexpr bool same(int(int, int)* x, int(int, int)* y) { return x == y; }

constexpr bool is_null(int(int, int)*? x) { return x == nullptr; }

bool hidden = same(lib::s::compare, lib::ints::compare); // error: true at run time, unknown here
bool two = same(local, lib::ints::compare); // error: also two different functions
bool itself = same(local, local); // error: also one function with itself
bool none = is_null(local); // fine: `false`, a function is never null
```

Each error is ``cannot compare pointers to functions in a constant expression``, at `x == y`, with the label `this compares pointers to functions`, the call as a related span, and the note `two names may be one function, which is known only when the program is linked`. A call of `same` in a function is an ordinary call, and compares the pointers when the program runs. A pointer to a function compared with one to an object is a type error already, and `<` on pointers to functions is ``cannot compare pointers to functions with `<` ``.

A constant must have the value that the same expression has when the program runs. Two different names can be one function, through a module alias, an ascription or a functor, and only `mono` finds out which function a name is. Before `mono`, a module sees only the interfaces of the others, so `main.clm` cannot know that `lib::s::compare` is `lib::ints::compare`.

The alternatives were to answer for some pairs and stop for the others, and to find out in the check what a name stands for. The first was the rule before: one name is equal to itself, and two functions that the module defines differ. It is more to explain and buys little, as comparing functions in a `constexpr` body is rare. The second is a part of what `mono` does, and it works only where the target can be seen, which `lib::s` is not ("A `constexpr` function of an interface is defined there"). The rule can be relaxed later without breaking code, as a constant that is rejected now has no value to change.

Two pointers to objects compare with `==` and `!=` as in C++ ([expr.eq], [expr.const]). In one object they compare by address: a struct and its first member, an array and its element 0, and the members of a union are at one address. Pointers into two objects are not equal, unless one of them is one past the end of an array. Another object may start at that address, so the evaluation stops:

```c
type Point = struct { int x; int y; };
type Halves = struct { int[2] a; int[2] b; };

constexpr bool starts_together() {
    Point s = {};
    return (void*)&s == (void*)&s.x; // `true`: a struct starts with its first member
}

constexpr bool x_then_y() {
    Point s = {};
    return (void*)&s.x == (void*)&s.y; // `false`: `y` comes after `x`
}

constexpr bool two_locals() {
    int[2] a = {};
    int[2] b = {};
    return &a[1] == &b[0]; // `false`: two objects, and neither pointer is past the end
}

constexpr bool past_a() {
    Halves s = {};
    int* p = &s.a[0];
    int* end = &p[2]; // one past the end of `s.a`
    return end == &s.b[0]; // stops: `s.b` may start where `s.a` ends
}

bool together = starts_together(); // `true`, as when the program runs
bool apart = x_then_y(); // `false`
bool locals = two_locals(); // `false`
bool unknown = past_a(); // error: evaluation of the initializer of a module-level variable failed
```

The error has the label `this is only known when the program runs`, at `end == &s.b[0]`, and the call as a related span. When the program runs, `end` and `&s.b[0]` are one address, but the layout of another object, such as a second local, is up to the C compiler. The evaluation never guesses: what is neither clearly equal nor clearly unequal stops it.

A constant must have the value that the same expression has when the program runs, and `(void*)&s == (void*)&s.x` is `true` there. The alternative was to stop whenever the two paths into an object differ. It is simpler, but it rejects that comparison, which has a definite answer.

A constant whose value needs a function that names the constant is a cycle, also if the call never gets to the name. Decided (2027-01-01):

```c
constexpr int size(bool large) {
    if (large) {
        return N; // `size(false)` never gets here
    }
    return 4;
}

constexpr int N = size(false); // error: cycle detected when evaluating `N`
```

The value of a constant takes the place of its name when a body is checked, and a body is checked once, for every call. So `size` has no meaning until `N` has a value. It is the rule of `constexpr int A = B + 1; constexpr int B = A;`, where what matters is also what the text names. A function that calls itself is no cycle, as a call needs only the declaration of the function.

C++ does not have the question: a name is declared before it is used, so `size` could not name `N`.

The alternative was to look for the value of `N` only when an evaluation gets to it, which accepts the program above, with `N` as 4. A constant would then be a name in the body, and not a value, in every phase up to the evaluation, and whether a program has a cycle would depend on the arguments of its calls. The rule can be relaxed so later, as that only accepts more programs.

A struct whose members need a call that uses the struct is a cycle too, unless the call only has a pointer to it:

```c
type Buf = struct {
    int[size(nullptr)] cells; // fine: an `int[4]`
    Buf*? next;
};

constexpr int size(Buf*? other) {
    return other == nullptr ? 4 : 1; // needs nothing that is in a `Buf`
}

type Loop = struct { int[length()] cells; };

constexpr int length() {
    Loop l = {};                     // error: cycle detected when computing the members of `Loop`
    return 1;
}
```

This is C++'s rule. A class is incomplete until its `}`, and a function can take and compare pointers to it, but has no variable of it and looks at no member. The order of the file does not matter here, as for all names at module level: `size` and `Buf` can be written in any order.

Every declaration of a function says `constexpr`, or none does, as in C++ ([dcl.constexpr]):

```c
int first(int n);

constexpr int first(int n) {  // error: `constexpr` declaration of `first` follows a non-`constexpr` declaration
    return n;
}
```

The other way round is `` non-`constexpr` declaration of `f` follows a `constexpr` declaration``. If the definition could add the mark, a user who saw only the first declaration would not know that the function can be used in a constant.

Not decided yet:

- A `constexpr` function in a module type other than that of a `.clmi`, such as that of a functor's parameter. A call of `elem::rows(4)` in the functor would give a constant that depends on the parameter (see "No constant depends on the parameter").

### `constexpr` constants in a function

A function can declare its own constants. They are those of C23 (6.7.2), and a module's constants follow the same rules wherever C23 doesn't say otherwise.

```c
constexpr int twice(int n) { return n * 2; }

int main() {
    constexpr int N = twice(3);            // 6: the call runs at compile time
    constexpr int LAST = N - 1;            // 5: it can use the constants before it
    type Row = struct { int[N] cells; };   // and so can a type in the function

    Row row = {};
    int[N] xs = {};                        // an `int[6]`
    xs[LAST] = N;
    return row.cells[0] + xs[LAST] - N;
}
```

A constant is a value and not a variable: each use is the value, and nothing of the constant is left in the C. So one that is not used costs nothing, and has no warning, as at module level.

#### Its value is a constant expression

It can use the constants and the enumerators in scope, and call `constexpr` functions. A parameter is no constant, and neither is a local variable, also if it is `const`. That is C23's rule (6.6), and differs from C++, where a `const int` with a constant value is one.

```c
int plain(int n) { return n; }

void f(int n) {
    const int c = 2;
    constexpr int A = n;        // error: attempt to use a non-constant value in a constant
    constexpr int B = c;        // error: attempt to use a non-constant value in a constant
    constexpr int C = plain(1); // error: cannot call non-`constexpr` function `plain` in a constant expression
    constexpr int D;            // error: a constant needs a value
    constexpr int E = 1 / 0;    // error: evaluation of a constant failed
    int[A] xs = {};             // no second error: `A` has been reported
}
```

#### It has exactly the value that is written

The type of a constant must have its value exactly, and an integer constant or a `bool` needs a value of an integer type. This holds at module level, in a function, in a module type and in a functor alike.

```c
constexpr unsigned ALL = -1;              // error: constant does not fit in `unsigned int`, it would become 4294967295
constexpr bool YES = 2;                   // error: constant does not fit in `bool`, it would become `true`
constexpr float TENTH = 0.1;              // error: constant cannot be represented exactly in `float`
constexpr float ODD = 16777217;           // error: the same, as a `float` has 16777216 and 16777218
constexpr int TWO = 2.0;                  // error: mismatched types, expected `int`, found `double`
constexpr int CUT = 2.5;                  // error: the same

constexpr unsigned CAST = (unsigned)-1;   // fine: the cast says that the value changes
constexpr float LITERAL = 0.1f;           // fine: the literal is a `float`, and so is its value
constexpr float HALF = 0.5;               // fine: a `float` has it exactly
constexpr unsigned char LARGE = 200;      // fine: an `unsigned char` has it
constexpr float INFINITE = 1e300 * 1e300; // fine: too large for a `double`, so it is infinite, which every floating type has

void f() {
    constexpr unsigned all = -1;          // error: the same as at module level
    constexpr int two = (int)2.0;         // fine
}
```

Each help is what to write instead: `0.1f` for `0.1`, `2` for `2.0`, and the cast where no literal has the value: for `-1` as an `unsigned`, for `2.5` as an `int`, and for `1e-60` as a `float`, as `1e-60f` is zero.

Only a constant follows this rule. A variable, an argument and a result convert as before, also in a `constexpr` function:

```c
unsigned all = -1;                                   // fine: 4294967295
float tenth = 0.1;                                   // fine: rounded

constexpr unsigned same(unsigned n) { return n; }

constexpr unsigned ALL = same(-1);                   // fine: the argument converts, and the result is an `unsigned`
```

- This is C23's rule (6.7.2), and it is a safe default: the value that a reader sees is the value that the constant has.
- The alternative was to convert the value as that of a variable. A constant at module level did that before. It would break the standard, and `constexpr unsigned ALL = -1;` is not worth that, as a cast says the same.
- An expression of an integer type can have floating operands, as in `constexpr int N = (int)(1.5 + 2);` and `constexpr bool LESS = 1.5 < 2.5;`. C23 leaves that open, and clang accepts it. The length of an array is stricter: see "An integer constant expression computes with integers".

#### No floating operation in it divides by zero or gives a NaN

```c
constexpr double NOTHING = 0.0 / 0.0;               // error: evaluation of a constant failed, this divides by zero
constexpr double INFINITE = 1.0 / 0.0;              // error: the same
constexpr double LOST = 1e300 * 1e300 * 0.0;        // error: evaluation of a constant failed, this gives a NaN
constexpr bool DIFFERS = 0.0 / 0.0 != 0.0;          // error: the division fails, though the value is a `bool`

constexpr double LARGE = 1e300 * 1e300;             // fine: an infinity, as the result is only too large
constexpr double CHOSEN = true ? 1.0 : 0.0 / 0.0;   // fine: the division is not evaluated

double nothing = 0.0 / 0.0;                         // fine: a variable, which is a NaN

constexpr double ratio(double a, double b) { return a / b; }

constexpr double OF_CALL = ratio(1.0, 0.0);         // error: this divides by zero, in `ratio`

double at_run_time(double a) {
    return ratio(a, 0.0);                           // fine: an infinity or a NaN
}
```

- The rule is about each operation that is evaluated, and not about the value that the constant has in the end. It is one for `+`, `-`, `*` and `/`. `-x`, a comparison and a conversion of a NaN are fine.
- It is what clang does. C23 leaves it open, and then Clam follows clang and is never more lenient ("Goals"). Integers already had it: `1 / 0` is an error.
- It holds wherever a constant is needed, so also for the length of an array, an enumerator and a `case` label. The initializer of a variable is none of these: clang accepts `0.0 / 0.0` there, and a call in it follows the same rule as the initializer.
- A constant can still be a NaN or an infinity from a C header, as `NAN` and `INFINITY` of `<math.h>`, which clang accepts too. But `NAN + 1` is an error, as the result is a NaN again. A macro that clang rejects in a `constexpr` constant, as `#define NOTHING (0.0 / 0.0)`, is not a constant in Clam either. It can be used in what the program computes and in the initializer of a variable.
- The alternative was the arithmetic of IEC 60559 at compile time too, which gives every operation a value. Then a mistake in a constant would become a NaN in silence.

#### An integer constant expression computes with integers

The length of an array, an enumerator, the width of a bit-field, the index of a designator and the label of a `case` are integer constant expressions. A floating literal can be in one only as the operand of a cast to an integer type.

```c
constexpr double HALF = 0.5;

int[(int)2.5] literal = {};              // fine: a literal, and a cast right before it
int[(int)(1.5 + 2)] sum = {};            // error: cannot use a floating operand in the length of an array
int[(int)HALF + 1] named = {};           // error: the same, as `HALF` is not a literal
int[1 || 0.5 > 0] unevaluated = {};      // error: the same, though nobody needs the 0.5

type Kind = enum { LARGE = 2.5 > 1.0 };  // error: cannot use a floating operand in an enumerator

constexpr int SIDE = (int)(1.5 + 2);     // fine: the value of a constant is another rule
int[SIDE] cells = {};                    // fine: `SIDE` is an integer

int f(int n) {
    switch (n) {
        case (int)(1.5 + 2): return 1;   // error: cannot use a floating operand in a `case` label
        case SIDE: return 2;             // fine
        default: return 0;
    }
}
```

- This is what clang does under `-pedantic-errors`, and Clam is never more lenient than that ("Goals"). Without the flag, clang accepts each of these as an extension.
- C23 has nearly the same rule (6.6), but it allows `(int)HALF`: a named constant of an arithmetic type can be right after a cast, as a literal can. Clang does not allow it, and Clam follows clang here, as it can be stricter than C.
- The help is to name the value: a `constexpr int` of it can be used in each of these places.
- A cast to `bool` is no cast to an integer type here, so `(bool)0.5` is an error too. Clang accepts that one and rejects `(bool)2.5`. C23 allows both, as `bool` is an integer type there.
- A call of a `constexpr` function is a value if its arguments are, which can be floating numbers: `int[rounded(2.5)] xs = {};` is fine. C has no such functions, so clang has no rule for them.
- The alternative was to accept what has a value, as Clam did before. Then C that clang rejects would compile, for nothing that a constant with a name does not give.

What is not evaluated has to be made of constants as well:

```c
type Point = struct { int x; int y; };

int plain(int n) { return n; }

constexpr int twice(int n) { return n * 2; }

int f(int v, Point p, int* ints) {
    switch (v) {
        case 1 || 1 / 0: return 1;              // fine: the division is not evaluated, and has constants
        case 2 + (0 && p.x): return 2;          // error: attempt to use a non-constant value in a `case` label
        case 3 + (0 && ints[0]): return 3;      // error: the same
        case 4 + (0 && plain(1)): return 4;     // error: cannot call non-`constexpr` function `plain` in a constant expression
        case 5 + (0 && twice(1)): return 5;     // fine
        case 6 + (0 && twice(v)): return 6;     // error: attempt to use a non-constant value in a `case` label
        case 7 + (0 && "ab".len > 0): return 7; // error: the same, as where it is evaluated
        default: return 0;
    }
}
```

- Clang rejects each of these that C has: a variable, a member, an element, `*p`, `&x`, `n++`, a string, a compound literal, and a call.
- What only Clam has follows one rule: it is allowed if it would be a constant where it is evaluated. So a call of a `constexpr` function, `p ?? q`, `p!` and `#to_enum` are fine if they are made of constants. `.len` and a slice are never a constant, and so are not allowed here either.
- The alternative was to allow those two, as no rule of C is about them. Then `"ab".len` would be fine in a part that nobody evaluates, and an error everywhere else.

A macro of a C header is an exception on purpose. It counts as its value, whatever is in it:

```c
// flags.h
#define MASK (-1 << 4)
#define CUT ((int)(1.5 + 2))
```

```c
module flags = #include "flags.h";

int[flags::MASK + 20] xs = {};      // fine: an `int[4]`, and clang rejects `int xs[MASK + 20];`
int[flags::CUT] ys = {};            // fine: an `int[3]`, and clang rejects `int ys[CUT];`

constexpr int MASK = flags::MASK;   // fine: -16, and clang rejects it
constexpr int SAME = -1 << 4;       // error: evaluation of a constant failed, this shifts a negative number left
```

- Clang knows the value of each, and has an error only for how it is written. Who uses a header of the system cannot edit it. `-1 << 4` in Clam can be written as `-16`.
- Nothing fails later, as the C that Clam generates has only the value.
- The alternative was to ask clang for each integer macro if it can be a `constexpr` constant, as it is asked for the floating ones. A mask of a system header could then no longer be used. A floating macro that clang rejects there is a division by zero or a NaN, as `(0.0 / 0.0)`, and stays an error. None of the macros of `<math.h>` and `<float.h>` of glibc is one.

#### It is not `volatile` or `restrict`

A `volatile` variable is read from memory each time, and a constant is not in memory. C23 forbids the qualifier (6.7.2), and `restrict` too. `_Atomic`, the third one that it names, is not supported yet on any variable.

```c
constexpr volatile int V = 1;                // error: a `constexpr` constant cannot be `volatile`
constexpr int* restrict NOWHERE = nullptr;   // error: a `constexpr` constant cannot be `restrict`
constexpr const int N = 1;                   // fine: a constant is `const` anyway

void f() {
    constexpr volatile int v = 1;            // error: a `constexpr` constant cannot be `volatile`
}
```

It is the same error if the qualifier comes from a typedef of a C header.

#### It is in scope in its own value

The scope starts before the initializer, as for every variable in C23 (6.2.1), so a constant hides one of the same name outside the block there too. Its value would need itself, which is the error that a module's constant gets. With `auto`, the name is in scope after the initializer, as for other variables.

```c
constexpr int N = 4;

void f() {
    constexpr int N = N + 1;     // error: cycle detected when evaluating `N`
    constexpr auto M = 3L;       // a `long` of 3
    constexpr auto K = K + 1;    // error: cannot find `K` in this scope
}
```

Like a variable, it belongs to its block, its loop, its header or its clause of a `switch`. No jump can go past it into its scope, as each clause is a scope of its own:

```c
int f(int n) {
    constexpr int THREE = 3;

    switch (n) {
    case THREE:
        constexpr int K = 30;
        return K;
    case THREE + 1:
        constexpr int K = 40;    // fine: another constant
        return K;
    default:
        return THREE;
    }
}
```

`if`, `while`, `switch` and `for` can declare one in their header. With nothing after it, the constant is the condition, as a variable is: `if (constexpr int DEBUG = 0) { ... }`.

#### In a `constexpr` function

A parameter is not a constant there either, so the constants of the function have one value for all calls, and are evaluated once, when the function is checked. A constant that calls its own function is a cycle, as the body has to be checked before it can run. In C++ it is an error for the same reason.

```c
constexpr int area(int n) {
    constexpr int SIDE = 3;
    return n * SIDE * SIDE;          // fine
}

constexpr int self(int n) {
    constexpr int K = self(1);       // error: cycle detected when checking `self`
    return K + n;
}

int[area(2)] cells = {};             // an `int[18]`
```

#### What is not implemented

As at module level, each of these says that it is not implemented yet: a constant of a pointer, a slice, an array, a struct or a union, `&N`, and a name of a type in the value. So does `static` on a constant, as on any variable in a function.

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
- Compile-time evaluation beyond `constexpr` functions: parameters that are constant at every call, and types computed at compile time (see "`constexpr` functions").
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
