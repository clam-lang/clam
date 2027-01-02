# Interface and check

These two phases give everything a type. `Interface` reads the declarations at the top level of a file, which is all that another module can know of it. `Check` then goes through the function bodies.

The body of a `constexpr` function is between the two. A type can call it, so it is checked while the interface is read ([below](#a-constant-in-a-type-can-call-a-constexpr-function)).

```
 syntax    names (Modules.t)      types of the modules that are included
      \        |                  /
       \       |                 /     names in bodies (Resolve.t)
          Interface.read  ----------  /
               |
               |  Interface.t: the type of each name at the top level
               |  the checked `constexpr` functions
               |
               |      syntax, and the names in bodies (Resolve.t)
               |     /
          Check.run
          /        \
   Typed.t          diagnostics
      |
    Lower
```

The driver passes `Check` one `Interface.t`, with the module's own types and those of the modules that it includes.

A `Typed.t` is still a tree with the shape of the program, but there is no syntax in it. It has symbols instead of names, a type on every expression and a value for every literal.

## One program, from its text to its typed tree

```c
type Node = struct {
    int value;
    Node*? next;
};

long value_or(Node*? node, int otherwise) {
    if (node == nullptr) {
        return otherwise;
    }
    return node.value;
}
```

A `T*` is never null and a `T*?` can be. So the last line is right only because of the `if` above it.

**1. The names** are found by the phases before. `Node` is a type and `value_or` a function. Each `node` and each `otherwise` in the body is a parameter.

**2. The type `Node`.** `Interface` finds a struct and gives it an id: the place where the `struct` is written. The members are not read yet, as `next` needs `Node`, which has no type before this step is over.

**3. The function.** Its type is `long(Node*?, int)`.

**4. The members of the struct.** By now `Node` stands for a struct, so `Node*?` can be read. The `Interface.t` is then complete:

```
 types      Node      ->  Struct, at offset 12 of main.clm
 values     value_or  ->  Function long(Node*?, int)
 structs    offset 12 ->  value: int,  next: Node*?
```

**5. The condition.** `Check` starts with the body. The operands of `node == nullptr` have different types, so `nullptr` is converted to a `Node*?`.

**6. The two sides of the `if`.** The condition says that `node` is null where it holds, and that it is not null where it fails. The first side ends in a `return`. So after the `if`, `node` is known not to be null.

**7. The returns.** `otherwise` is an `int` and a `long` is needed, so a conversion is added. `node` is read as a `Node*` now, and `node.value` follows it:

```
 If
   condition    Compare Eq : bool
                  |-- Load (Variable node) : Node*?
                  +-- Coerce : Node*?               not in the program
                        Null
   then         Return
                  Convert : long                    not in the program
                    Load (Variable otherwise) : int
 Return
   Convert : long                                   not in the program
     Load : int
       Member value
         Deref                                      not in the program
           Load (Variable node) : Node*             it was a Node*? above
```

`Lower` makes Core from this without knowing the rules for conversions or for null (`clamc --emit-core`, where the struct is left out here):

```
long value_or(Node* node, int otherwise) {
  bool %3 = node == nullptr;
  if (%3) {
    long %4 = (long)otherwise;
    return %4;
  }
  long %5 = (long)node->value;
  return %5;
}
```

Without the `if`, step 7 finds a `Node*?`:

```c
type Node = struct {
    int value;
    Node*? next;
};

long value_of(Node*? node) {
    return node.value;
}
```

```
error: cannot dereference a pointer that may be null
    ┌─ main.clm:7:12
  7 │      return node.value;
    │             ^^^^ `Node*?` may be null
    = help: check it first, as in `if (p)`, or use `p!` if it is never null
```

## Interface

`Interface.read` gives what the names at a module's top level are:

- the type of each function and variable, and its linkage
- what each `type` stands for
- the members of each struct, and the enumerators of each enum
- what a module that was given a module type is made from (`realized`). It is for [Mono](mono.md) and not for `Check`.

`Interface.Elaborate` is the part that turns a written type into a `Ty.t`. It reports the types that are not implemented. `Check` uses it too, for the types in function bodies.

### A type can be used before it is defined

```c
type Row = Cell*;
type Cell = int;
```

So definitions are not read in order. Each waits in a map until it is first needed, and then goes from waiting to being defined to defined (`type_of`). While `Row` is being defined, `Cell` is asked for, and is read then.

A type that is asked for while it is being defined is defined as itself, which is an error:

```c
type T = T*;
```

```
error: type is defined as itself
    ┌─ main.clm:1:10
  1 │  type T = T*;
    │           ^ refers to the type being defined
```

Such a circle can go through another file, as a `.clm` can include a module that includes its own interface:

```c
// lib.clmi
module type Pointer {
    type Q;
}

module s : Pointer;
```

```c
// shape.clm
module lib = #include "lib";
type Q = lib::s::Q*;
```

```c
// lib.clm
module shape = #include "shape";
module s = shape;
```

```
error: type is defined as itself
    ┌─ lib.clm:2:12
  2 │  module s = shape;
    │             ^^^^^ its `Q` leads back to itself
```

In `lib.clm`, `s::Q` stands for `shape::Q`, and `shape::Q` is what the interface of `shape` gives, with `lib::s::Q` in it. Both wait in the map as definitions do (`Stands_for` and `Given`), so coming back to one is found there too. Neither has a place in `lib.clm`, so the error is at the definition of `s` (`check_real_types`).

A functor can lead back in the same way:

```c
// sigs.clm
module type Any { type Key; }

module type Makes { module make(elem : Any) : Any; }
```

```c
// lib.clmi
module sigs = #include "sigs";
module c : sigs::Makes;
```

```c
// coll.clm
module sigs = #include "sigs";
module lib = #include "lib";

module make(elem : sigs::Any) {
    module inside = lib::c::make(elem);
    type Key = inside::Key;
}
```

```c
// lib.clm
module c = #include "coll";
```

```
error: type is defined as itself
    ┌─ lib.clm:1:12
  1 │  module c = #include "coll";
    │             ^^^^^^^^^^^^^^^ its `Key` leads back to itself
```

What is asked for first is then often a type of the other file, which has no place in `lib.clm` either. So `define` notes where `lib.clm` defines the functor, each time that it goes from `lib::c::make` to `coll::make` (`cyclic_at`).

With `module s : Pointer = shape;` the error is the same, but it is found later. This `s` keeps to itself what its `Q` is, so here `s::Q` stays an abstract type. Only the comparison of `s` with `shape` says that it is an `s::Q*` (`check_real_names`).

A module type and the file around it can need each other's types in the same way. So the file is first taken apart (`parts`): a scope for the file, one for each module type and each functor in it, and an instance for each `S<N = T>`, each `module m : S = a;` and each parameter of a functor. The definitions of all of them are in the one map. `Elaborate.inside` gives an elaborator that sees other names and shares what is known of the bodies.

### A name for a type is not a type of its own

After `type Pixel = Point;`, `Pixel` is only another name for what `Point` is. `Ty.t` has no constructor for a named type.

A struct is known by the place of its body (`Symbol.Body_id`): the module, whether it is in the `.clmi`, at the top level of the `.clm` or in a function, and the offset. An enum is known by the place of its body too. Two bodies are two types, also if they have the same members.

### The members of a struct wait until they are needed

A struct can have a pointer to itself, so its members are not a part of the `Ty.t`. They are in a separate map. Most are read after the names are bound (`Elaborate.finish`). A call in a type can need some earlier ([below](#a-call-in-a-type-can-use-the-structs-of-the-file)).

`Body_progress` says how far each struct is, and in which order they are read. A struct is known once every struct that it holds is known:

```c
type Line = struct { Point from; Point to; };
type Point = struct { int x; int y; };
```

```
Line     waiting -> being read -> read ................. -> known
                                   |                     ^
                                   | needs `Point`       |
                                   v                     |
Point    waiting -> being read -> read -> known ---------+
```

What can only be found with the members of others is found in the last step, once for each struct: that it is too large, or that something is wrong with what it holds. So it makes no difference whether a call or `finish` was the first to need it.

A member that has its own struct in it by value is reported:

```c
type A = struct { B b; };
type B = struct { A a; };
```

```
error: recursive type has infinite size
    ┌─ main.clm:2:21
  2 │  type B = struct { A a; };
    │                      ^ recursive without indirection
    = help: use a pointer, `T*` or `T*?`, to break the cycle
```

A pointer to an array of itself has an end, but C can't declare it. `struct Node (*next)[3];` needs the size of a `Node`, which is not known before the `}`. So it is an error too (`Ty.bodies_needed_first`):

```c
type Node = struct { int n; Node[3]* next; };
```

```
error: the elements of an array need the type that is being defined
    ┌─ main.clm:1:38
  1 │  type Node = struct { int n; Node[3]* next; };
    │                                       ^^^^ recursive through an array
    = note: as in C, an array needs the size of its elements, also behind a pointer
    = help: use a pointer to an element or a slice, `T*` or `T[]`
```

The type of that member becomes `Ty.Error`. So later phases can walk the members of a struct without a check for cycles.

Structs that need each other are found as the groups of Tarjan's algorithm, which goes through each struct once. Asking of each struct whether it is in itself would be quadratic for a chain of them: 8000 structs, each with the one before in it, took 24 seconds that way, and take 0.15 now. Of a group, the last struct in the file is reported, whichever was needed first.

### `const` is about a place, or about what a pointer points to

```
 const int* const p
     |        |
     |        +---- the place p:         p = q;   is an error
     +------------- what p points to:    *p = 1;  is an error
```

`const` and `volatile` say what can be done with a place (`Ty.access`). The alignment that a typedef of a C header gives (`Ty.alignment`) says where the place is. Both are in two positions:

| | Where it is kept | Example |
|---|---|---|
| what a pointer or a slice points to, through it | in the type | `const int*` |
| a variable, a member or an element | in a `Ty.slot`, which is a type, the access to the place itself and its alignment | `int* const p` |

The two meet at `&`. The address of a place is a pointer with the access to that place (`Ty.pointer_to`), so the `const` of a member goes into the type of a pointer to it:

```c
type Size = struct {
    const int width;
    int height;
};

void f(Size* size) {
    int* h = &size.height;
    int* w = &size.width;
}
```

```
error: mismatched types
    ┌─ main.clm:8:14
  8 │      int* w = &size.width;
    │               ^^^^^^^^^^^ expected `int*`, found `const int*`
    = note: a conversion cannot remove `const`
```

As in C, an array and its elements have the same access. So it is only on the slot that holds the array: an element in it, or a slice of it, takes it from there.

A `const` parameter is `const` only in the body, so a signature has only the types of its parameters. `Check` finds what is about the parameter itself with `Elaborate.about_param`. A `restrict` on a parameter itself is a part of the signature, as a caller relies on it: `int(int* restrict, int)` and `int(int*, int)` are two types (`DESIGN.md`, "`restrict` on a parameter is a part of the function type"). An argument is a value, which is never `restrict`, so a call checks it against the type without it (`arguments` in `lib/check/expression.ml`, and the same in `Core_check`). A function of a C header has a `restrict` on a parameter where every declaration of it has one (`docs/internals/c_headers.md`, "A function has the `restrict` on a parameter that all its declarations have").

### An alignment is as `const`, but for a part of a place

After `typedef unsigned int packed_uint __attribute__((aligned(1)));`, a `virtio::packed_uint` is an `unsigned int` at any address. Nearly every place has its type's own alignment, `Own`, and then there is nothing to work out. The others are `More 16` or `Less 1`.

A part of a place takes the `const` of the whole as it is. Its alignment depends on the sizes, so `Parts` asks `Layout`:

| The place | Its parts |
|---|---|
| a `More 16` array of elements of 16 bytes | each is `More 16` |
| the `p[i]` of a pointer to a `More 16` `int` | `Own`, as the second is at 4. `*p` is `More 16`. |
| a struct that is `Less 1` | a member is `Less 1`, unless it is a `char` |
| a struct that is `More 16` | as each member is declared |

A pointer converts if what it points to promises enough (`Qualifier.promises`, in `Ty.coerces`). If it does not, and would otherwise convert, `Lost_alignment` finds the numbers and the typedef for the note. A C struct or union with a member that is not implemented has no number there, as its members are not kept (`State.layout_of` is `None`). The note then says "its own alignment".

### `restrict` is a part of the type of a pointer

It is about a pointer, so it is in the type of one (`aliasing`), also of one that a variable or an array holds.

As in C, a copy of a `restrict` pointer is not `restrict`. `Ty.drop_outer_restrict` is the type of what is read from a place, and every `Typed.expr` has such a type. What is behind another pointer keeps it, as in `int* restrict*`.

### One function says what is a subtype

`Ty.is_subtype` says which type can be used as another with no change, also to C (`DESIGN.md`, "A pointer to a function can be used as one of a supertype"):

```c
int careful(int*? p) { return p == nullptr ? 0 : *p; }

int(int*)* f = careful; // fine: a caller through `f` gives no null
```

It goes down both types at once. Here are the steps for `f`, whose type is the supertype:

```
is_subtype  int(int*?)*  int(int*)*     two pointers to functions: go on with the functions
is_subtype  int(int*?)   int(int*)      a function: the parameters change sides
is_subtype  int*         int*?          a pointer that is never null: yes
is_subtype  int          int            the results stay: yes
```

Each promise says its order only once: null in the arm for `Optional`, `restrict` in `keeps_promise`, and the alignment in `Qualifier.promises`. Behind a pointer to anything but a function, and in a slice or an array, `agrees_with` asks for the same types.

| Who asks | For what |
|---|---|
| `Ty.coerces` | every conversion with no cast. What is more than a subtype, such as `const`, is in its own arms, which look only at the outermost pointer. |
| `Matching.match_function` | a function of a module and the member of its module type |
| `implement` in `lib/interface/interface.ml` | a declaration of the `.clm` and the one of its `.clmi` |

`Matching` has its own idea of which structs are the same, `same_body wanted found`. The sides change with each function in a parameter, so `is_subtype_with` turns `same_body` around with them.

`Check` wraps the value in a `Coerce`, which Core writes as a cast where the two types differ there. Core has no optionals, so a null is no difference. `Core_type.is_subsignature` is the same rule, written a second time for `Core_check`, so that a mistake in `Ty` is found. `lib/ty/test/subtype_test.ml` compares the two on random types, and checks that a subtype of a subtype is one, and that two that are subtypes of each other are the same.

The C has no such cast (`is_implicit` in `c_backend.ml`). Both types have to be one in C, or a call would be undefined, and without the cast the C compiler checks it. That is why a slice with another alignment is no subtype: it is another struct in the C.

A cast between pointers to functions that drops such a `restrict` is accepted, with a warning (`DESIGN.md`, "A cast that drops a `restrict` of a parameter is a warning"). `cast` in `expression.ml` asks `Ty.first_dropped_restrict` for the first parameter that loses it, and reports `Errors.cast_drops_restrict`. A cast that adds the `restrict` is a coercion, which the arm above it takes, so it gets none.

### Enumerators are constants beside the enum

`Ty.enum` has the underlying type of the enum. The enumerators are in a map beside that of the structs.

As in C, an enumerator is also a name in the scope that the enum is written in. `Elaborate` gives each to the `declare` of that scope twice: as `Being_read` when the body begins to be read, with a way to evaluate its value, and as `Read` when the enum is known. `Interface` and `Check` keep it, under the symbols that `Modules` and `Resolve` gave the names: an integer until the body ends, and then a constant of the enum (`Interface.Enumerator`).

### A constant in a type is evaluated by `Check`

The length of an array, the value of an enumerator, the width of a bit-field and an index in the initializer of a `T[*]` are expressions. Evaluating those is the work of `Check`. `Check` depends on `Interface`, so `Interface.read` is given what it needs of it as an argument, `Check.constexpr`, and `Elaborate` calls the `constant` in that.

```c
module stdio = #include "<stdio.h>";

type Buffer = char[N * 2]; // `N` is below
constexpr int N = 4;
type Size = enum { SMALL = 1, LARGE = SMALL * N };

int[(int)LARGE] table = {};     // an `int[4]`
char[stdio::BUFSIZ] line = {};  // a `char[8192]` on this machine
```

For `SMALL * N`, the steps are these:

1. `Resolve.in_initializer` finds a symbol for each path in the scope where the type is written, as for any initializer there.
2. `Interface` says what each path stands for (`Interface.names_in_constant`). `SMALL` is an enumerator of the body that is being read, an `int` of 1. `N` is a `constexpr` constant that has not been evaluated, so it is evaluated now, to an `int` of 4.
3. The expression is checked as any other, in a module that has only those two constants, and `Constant.required` gives 4.

The value comes apart from what there is to report, as an expression with a warning still has a value. A variable has none, so its name is an error, and a name of a type, as in a cast, is not implemented:

```c
type Size = enum { SMALL = 1, LARGE = SMALL * 4 };

int count = 4;
int[LARGE] table = {};
int[count] counts = {};
```

```
error: mismatched types
    ┌─ main.clm:4:5
  4 │  int[LARGE] table = {};
    │      ^^^^^ expected an integer, found `Size`
error: attempt to use a non-constant value in the length of an array
    ┌─ main.clm:5:5
  5 │  int[count] counts = {};
    │      ^^^^^ non-constant value
```

`LARGE` is an error, and `(int)LARGE` is not, as an enumerator has the type of its enum once the body ends, and an enum is not an integer (`SPEC.md`, section 2). Inside the body it is an integer, as in C23.

A constant in a type in a function goes the same way. Its names were found by `Resolve.run` with the others of the function, and `State` says what each is: a local enumerator, or something of the module. A parameter or a local variable is not a constant.

### What a constant names is found on demand

A type can be read before a declaration that it needs, as the order of declarations does not matter at the top level. So `Interface` finds the value of a name when a constant asks for it (`found` in `interface.ml`):

| The name is | It is found |
|---|---|
| a `constexpr` constant of the file | by evaluating it, if it is still `Waiting` ([below](#a-constexpr-constant-is-evaluated-when-the-interface-is-read)) |
| an enumerator of a body that is being read | by evaluating its value in that body, if it has none yet |
| an enumerator of a `type` of the file | by reading that type, which reads the body |
| a function of the file | by reading its declarations, which give its type and say whether it is `constexpr` |
| a constant of a module that has a module type, as `s::SIZE` for `s : Sized` | as the constant of the module type |
| a constant of another module, or a macro of a C header | in what that module gave |

The enumerators of one body are evaluated in order, but one that is asked for first is evaluated first. So one can name another below it, as anything at the top level can, and one that needs itself through the others is a cycle:

```c
type Order = enum { FIRST = SECOND - 1, SECOND = 5 }; // `FIRST` is 4
type Cycle = enum { ONE = TWO, TWO };                  // `TWO` is `ONE + 1`
```

```
error: cycle detected when evaluating `ONE`
    ┌─ main.clm:2:21
  2 │  type Cycle = enum { ONE = TWO, TWO };                  // `TWO` is `ONE + 1`
    │                      ^^^ its value needs itself
```

A type that is read while it is being read is a cycle too. Here `Kind` needs `Lengths` for its underlying type, and `Lengths` needs `A`:

```c
type Kind = enum : Lengths { A = 1 };
type Lengths = int[(int)A];
```

```
error: cycle detected when evaluating `A`
    ┌─ main.clm:2:25
  2 │  type Lengths = int[(int)A];
    │                          ^ needs the enum that declares it
```

So is a function whose type needs a call of the function. All the declarations of a name are read together, in the order of the file, when the first thing needs it (`Declaration_progress`). `f` is asked for here while it is being read:

```c
constexpr int f(int[f(1)]* p) { return 1; }
```

```
error: cycle detected when computing the type of `f`
    ┌─ main.clm:1:21
  1 │  constexpr int f(int[f(1)]* p) { return 1; }
    │                      ^ this needs the type that it is a part of
```

### A constant in a type can call a `constexpr` function

```c
int[width()] row = {};                     // an `int[16]`
constexpr int width() { return 2 * HALF; }
constexpr int HALF = half(16);
constexpr int half(int n) { return n / 2; }
```

The type of `row` is read first, when nothing else is known, and everything that it needs is found on the way:

```
row      its type needs a call of `width`
width      its declaration is read: int()
width      its body is checked, which names `HALF`
HALF         is evaluated, which needs a call of `half`
half           its declaration is read, and its body checked
half           runs with 16: 8
HALF         is 8
width      runs: 16
row      int[16]
```

- `Check.constexpr` makes the state for checking functions once for a file. It asks `Interface` for what a name is, with the same function (`on_demand` in `interface.ml`) that finds the names in a constant. After the file is read, `Check.run` asks a map of what was found instead (`Interface.declarations`).
- Each function is checked once, aside from what is being read (`Constexpr_functions`). Those that no constant has called are checked at the end of `Interface.read`. What comes out is a value, `Check.constexpr_functions`, and `Check.run` takes the functions from that.
- The call itself goes as in the body of a function ([below](#a-call-of-a-constexpr-function-runs-on-its-core)).

Everything that is found on demand has a mark while it is being found, so needing itself is an error and never a loop:

| What needs itself | Mark | Error |
|---|---|---|
| the value of a constant | `Being_evaluated` | ``cycle detected when evaluating `N` `` |
| the type of a function or a variable | `is_being_read` | ``cycle detected when computing the type of `f` `` |
| a type | `Being_defined` | `type is defined as itself` |
| an enumerator, in a function that its enum needs | `Being_defined`, of the enum | ``cycle detected when evaluating `A` `` |
| the body of a function | `Being_checked` | ``cycle detected when checking `f` `` |
| the members of a struct | `Being_read`, in `Body_progress` | ``cycle detected when computing the members of `Buf` `` |
| an enumerator in a struct, in a function that its enum needs | `Item_being_read`, of the member | ``cycle detected when evaluating `A` `` |

A constant and a function that need each other are reported at the constant, whichever was asked for first:

```c
constexpr int N = size(false); // error: cycle detected when evaluating `N`

constexpr int size(bool is_large) {
    return is_large ? N : 1; // the value of `N` takes its place when this is checked
}
```

If `size` comes first, `N` is evaluated while `size` is `Being_checked`. `Check` then says so (`Needs_function_being_checked`), and `Interface`, which knows the name of the constant, reports it.

#### A call in a type can use the structs of the file

```c
int[area(2, 3)] cells = {};               // an `int[6]`
constexpr int area(int a, int b) {
    Pair p = { a, b };                    // the members of `Pair` are read here
    return p.a * p.b;
}
type Pair = struct { int a; int b; };
```

`Check` asks for the members where a value is used, and not where the type is named (`State.without_size`): at a variable, a parameter, a result, `*p`, `p.a` and `xs[0]`. So a pointer alone does not need them:

```c
type Buf = struct { int[size(nullptr)] cells; };

constexpr int size(Buf*? other) {
    return other == nullptr ? 4 : 1;      // fine: `Buf` is being read, but nothing in it is needed
}
```

With a value it is a cycle, which is reported at the use. The type there becomes an `Error`, so nothing more is said about it:

```c
type Buf = struct { int[size()] cells; };

constexpr int size() {
    Buf b = {};
    return 1;
}
```

```
error: cycle detected when computing the members of `Buf`
    ┌─ main.clm:4:5
  4 │      Buf b = {};
    │      ^^^ this needs the members that it is a part of
```

C++ has the same rule: a class is incomplete until its `}`, and a pointer to it is fine before that. In C++ a class that comes later in the file is incomplete too. Here the order does not matter.

- If something asks for `size` before `Buf`, as `int[size()] cells;` does, the circle is closed at the other end: ``cycle detected when checking `size` ``, at the call in `Buf`.
- A function is lowered without the members of its structs. The evaluator asks for them when it goes into a value (`Elaborate.known_body`). It never goes into a struct that is not known then, as the function can only have a pointer to one.
- A struct of the module's own interface has to be read as well, as the types that the interface leaves abstract are put in its members (`Elaborate.wait_for_given`). The same goes for a struct that an application of a functor makes, which has the members of another.
- An array in a function can have elements of a struct that is being read, as `Buf[2]*`. Whether it is too large is found at the end of the file.

#### What is reported in a struct stops the calls that use it

A type that was reported is an `Error`, which cannot be lowered. `Constexpr_body` looks for one in the types of a function, and asks `Elaborate.has_reported_part` about the structs in them:

```c
type Bad = struct { int[0 - 1] n; int ok; }; // error: array length is not greater than zero
type Holds = struct { Bad bad; };

constexpr int held() {
    Holds h = {};
    return 0;
}
constexpr int pointed(Bad*? bad) { return 0; }

int[held()] a = {};          // nothing more is said
int[pointed(nullptr)] b = {}; // error: array length is not greater than zero
```

Each struct is marked once, when it is known, and a struct that holds a marked one is marked too. So a function does not go through the members of its structs. A call that uses others runs, and that does not depend on which struct was read first.

#### An enumerator in a struct needs only its own member

```c
type Door = struct {
    enum { SHUT, OPEN } state;
    int[width()] sizes;
};
constexpr int width() { return (int)OPEN + 1; }
```

An enumerator in a struct belongs to the module, as in C. If `OPEN` needed all of `Door`, it would depend on the order whether this is a cycle: not if `Door` is read first, as `state` is read before `sizes` then. So the members are read one by one, and `OPEN` needs only the first (`Elaborate.read_enumerator`).

### An enumerator of a variable cannot be named before the variable is read

The type of a variable is read where the variable is declared, so an enumerator in it, as the `ON` of `enum { OFF, ON } light = OFF;`, cannot be named in a type before then. That is not implemented.

### A `constexpr` constant is evaluated when the interface is read

Other modules use the value of a constant, so it is a part of the interface, as an `Interface.constant`. `Check` puts the value in place of each use, so a constant never reaches `Lower` or the C:

```c
constexpr int HALF = LIMIT / 2; // needs `LIMIT`, which is below it
constexpr int LIMIT = 64;

int main() { return HALF - 32; } // the C has `32 - 32`
```

`Interface.read` evaluates the constants after every declaration of the file and the members of its structs have been read, and on demand, as it defines its types. Each goes from `Waiting` to `Being_evaluated` to `Evaluated` (`Constant_progress`):

```
HALF     Waiting -> Being_evaluated ...................... -> Evaluated 32
                         |                                  ^
                         | `LIMIT` is asked for             |
                         v                                  |
LIMIT    Waiting -> Being_evaluated -> Evaluated 64 --------+
```

A constant that is asked for while it is `Being_evaluated` needs itself:

```c
constexpr int A = B + 1;
constexpr int B = A;
```

```
error: cycle detected when evaluating `A`
    ┌─ main.clm:1:15
  1 │  constexpr int A = B + 1;
    │                ^ its value needs itself
```

The evaluation is the `eval_const` of `Check.constexpr`, which works as `constant` does. It resolves the initializer in the scope of the constant, so `limits::LIMIT` is found too. Then it asks `Interface` for what each name in it stands for, which evaluates a constant that is still waiting. The initializer is checked against the declared type in a module that has only those values, and `Constant.required` gives the value. The type of the declaration is read when its first constant is evaluated, as it could name a constant too.

A constant that failed has no value, and a use of it is not reported again. A name of a type in the initializer, a constant of a struct, an array or a pointer, and `constexpr auto` are not implemented.

A constant of an enum is an `Enum_constant`, which keeps the enum and the number, and not an `Enumerator`. `Constant.required` gives an `Int_value` of the enum's integer type, so `constant_of_value` in `lib/check/constant_expression.ml` takes the declared type to tell the two apart. A use is a literal of the enum's type, as for an enumerator, so the enum stays strict:

```c
type Colour = enum { RED, GREEN };

constexpr Colour FIRST = RED;  // Enum_constant { Colour, 0 }
int[(int)FIRST + 1] one = {};  // fine: the cast makes it an `int`
int[FIRST] none = {};          // error: mismatched types, expected an integer, found `Colour`
```

Taking the address of a constant, `&LIMIT`, is not implemented either, as the constant is only a value. C23 allows it, so the error says that it is not implemented, and not the "cannot take the address of this expression" that an enumerator and a macro of a C header get, as in C. `no_address_of` in `expression.ml` tells them apart without a new constructor: a constant that Clam declares (`linkage = Native`, or in a function) and that is not an `Enumerator` is a `constexpr` one.

### A `constexpr` constant in a function is evaluated where it is declared

```c
int main() {
    constexpr int N = 3;
    int[N * 2] xs = {};
    return (int)xs[..].len - N;    // the C has `- 3`
}
```

`Statement` reads the type, and `Constant_expression.local` gives the value. It checks the initializer as a length in a function is checked: in a state of its own that has only the values of the names in it. The value goes into `State.constants`, beside the enumerators of the function:

```
before `constexpr int N`     N is not there
while `3` is checked         N -> Being_evaluated
after it                     N -> Evaluated (Some 3)
```

- A name in an expression finds it there (`kind_of` in `expression.ml`) and becomes a literal. A name in a length, or in the next constant, finds it through `name_in_function`. So nothing of `N` is in the typed tree.
- A constant that is asked for while it is `Being_evaluated` needs itself, and is reported as at module level. No other constant can be in between, as one can only name those before it.
- A constant that was reported is `Evaluated None`. A use of it is `Invalid` and says nothing. An `Invalid_stmt` stands where it is declared, so its function does not run at compile time. One in the header of an `if`, a `while` or a `switch` has its `Invalid_stmt` before that statement, as a header has only variables and a condition (`reported_in` in `statement.ml`).
- An error in the initializer of a constant of a `constexpr` function is found once, as the function is checked once. The constants that such functions declare are kept with the types of their variables (`State.kept`), for an editor.

### A `constexpr` constant has the value that is written

A constant at module level and one in a function go through the same function, `constant_value` in `constant_expression.ml`, so they have the same rules and messages:

```c
constexpr float TENTH = 0.1;       // error: constant cannot be represented exactly in `float`
constexpr volatile int V = 1;      // error: a `constexpr` constant cannot be `volatile`

int main() {
    constexpr int two = 2.0;       // error: mismatched types, expected `int`, found `double`
    return 0;
}
```

1. `forbidden_qualifier` looks at the declared type. For `V` nothing else is checked.
2. `Expression.unconverted_expr` checks the initializer against the declared type. A number of another type is left as it is written: `0.1` is a `double`. For a variable, `Expression.expr` converts it there, and reports one that does not fit. A constant has its own rule, so that is left out.
3. The number is evaluated as it is written. A division by zero in it is an error, also of floating numbers ([Core_eval](core_eval.md#it-runs-on-core-and-not-on-the-typed-tree)). Then `Constant.exactness` compares it with the type: `Rounded` for `TENTH` and `Not_an_integer` for `two`. Each case but `Exact` has its error.
4. An `Exact` one is converted to the type, which is the value of the constant.

The rule for all else is `Constant.conversion`, which lets a `float` round and `-1` fit an `unsigned`. The two are apart, as only a constant must keep its value (`DESIGN.md`, "It has exactly the value that is written").

### An integer constant has a value first, and then its operands are checked

`3` is the value of `(int)(1.5 + 2)`, and the expression cannot be the length of an array, as it computes with floating numbers (`DESIGN.md`, "An integer constant expression computes with integers"). So a length, an enumerator, a width, an index of a designator and a `case` label take two steps, in `Expression.required_integer`:

```c
constexpr double HALF = 0.5;

int[1 / 0] zero = {};            // error: evaluation of the length of an array failed
int[1 || HALF > 0] one = {};     // error: cannot use a floating operand in the length of an array
```

1. `Constant.required` evaluates the typed tree. `1 / 0` ends here.
2. `Constant_operands.check` looks for an operand that is not allowed, also in what is not evaluated. It finds `HALF`.

What is evaluated has a value by then. So a variable, a member or an element that the second step finds is in a part that is not evaluated, as `p.x` in `1 || p.x`. The step answers for every kind of expression, as `Constant` does for what is evaluated: what never has a value there is not allowed here. The argument of a `constexpr` function can have any type, so a floating number or a string is a value in one (`context` in `constant_operands.ml`). If a part of the expression was reported, the step says nothing.

The second step comes last, as its help is to give the value to a `constexpr` constant. That works only if there is a value.

It walks the syntax and not the typed tree, which has only `Int 2` for `(int)2.5` and for `(int)(float)2.5`, where C allows the first alone. So `Expression.cast` notes the type of each cast when it is first checked, and the step asks for that (`State.type_of_cast`). It must not read the type again: the type can have a length with a cast in it, as in `(int[f((int[1]*?)nullptr)]*?)nullptr`, which would be checked again too, and each level would double the work.

A floating constant has its `origin`, so that a macro of a C header counts as its value and a `constexpr double` does not. An integer macro has none, as it is a number like each other.

### The constant of a module is compared with its module type

A module is compared with its module type by the type of each constant, and then by its value:

```c
module type Buffer { constexpr int SIZE = 16; }

module plain { constexpr int SIZE = 32; }

module a : Buffer = plain; // error: `SIZE` does not have the value that the module type gives it
```

An `Enumerator` is a part of its enum, and `Matching` compares it with the enum, not alone. An `Enum_constant` is compared by its value, as the others are, and the error names the enumerator that has each value (`enumerator_text` in `mismatch.ml`):

```c
type Colour = enum { RED, GREEN };

module type Palette { constexpr Colour DEFAULT = RED; }

module green { constexpr Colour DEFAULT = GREEN; }

module a : Palette = green; // error: `DEFAULT` does not have the value that the module type gives it
```

```
error: `DEFAULT` does not have the value that the module type gives it
    ┌─ main.clm:7:22
  7 │  module a : Palette = green; // error: `DEFAULT` does not have the value that the module type gives it
    │                       ^^^^^ expected `RED`, found `GREEN`
```

### A name in a constant at module level is reported by `Interface`

An unknown name in a `constexpr` initializer is reported when the constant is evaluated, by `eval_const`, which resolves it with `Resolve.in_initializer`. That has to be so, as a `.clmi` never goes through `Resolve.run`. The same holds for an index that the length of a `T[*]` is counted from, which `Elaborate` evaluates through `constant`. `Resolve.run` finds the names of both again in a `.clm`, for the language server, but drops what it would report there (`module_variables` in `resolve.ml`):

```c
constexpr int LIMIT = MISSING + 1;               // error: cannot find `MISSING` in this scope, once
int[*] counted = { [UNKNOWN] = 1, [ALSO] = 2 };  // each name is reported once
```

So that each index is reported, `Elaborate` evaluates every one of them, also after one that has no value.

### Four types hold a value that is known when compiling

Each holds what one phase needs, so they are not merged. Their docs say more.

| Type | What it is | Holds what the others don't |
|---|---|---|
| [`Interface.constant`](../../lib/interface/interface_intf.ml) | what the name of a constant means to other modules | an `Enumerator` or an `Enum_constant`, with its enum |
| [`Typed.constant`](../../lib/typed/typed.ml) | what `Constant.eval` finds for a typed expression | addresses of variables, and aggregates |
| [`Core.constant`](../../lib/core/core.ml) | an operand of Core | the alignment of a type |
| [`Integer.typed_value`](../../lib/integer/integer.mli) | an integer and its type: the payload of `Interface.Integer_constant`, and the value of a length, a width or an enumerator in a type | only an integer |

`constant_of_value` in `lib/check/constant_expression.ml` makes an `Interface.constant` of the `Typed.constant` of a `constexpr` initializer. A use of an `Interface.constant` becomes a literal of the typed tree (`locate_name` in `expression.ml`), which `Lower` makes a `Core.constant`. `lib/lower/constant.ml` makes a `Typed.constant` a `Core.static`, for a variable, or a `Core.constant`, for a `case`.

### A type must be smaller than 2^60 bytes

Some C compilers accept nothing larger: clang 21 rejects a struct of 2^60 bytes, and an array of 2^61. `Elaborate` checks each body when it is known, and each array that was written in `finish`, as an array can be of a struct that comes later. `Layout` works out the size and the alignment that C gives a type.

Only the innermost type that is too large is reported, and not what it is in. In a function, `State.elaborated` calls `finish` after each type that is read.

### Every declaration of a name must have the same type

```c
int f(int a, bool b);
int f(int a, long b) {
    return a;
}
```

```
error: `f` redeclared with a different type
    ┌─ main.clm:2:5
  2 │  int f(int a, long b) {
    │      ^ previously declared as `int(int, bool)`
```

The parts that differ become `Ty.Error`, which agrees with every type. Here that is the second parameter, so the difference is reported once, and not again in the body or in a call.

### The declarations of a function agree on what a caller sees

Types that agree are not enough. The names of the parameters must be the same in each declaration too (`DESIGN.md`, "The declarations of a function agree on what a caller sees"). A `restrict` on a parameter itself is in the type, so a declaration without it is `redeclared with a different type`.

```c
int scale(int* restrict out, int n);

int scale(int* restrict dst, const int n) {
    *dst = n;
    return n;
}
```

```
error: `scale` redeclared with a different name for a parameter
    ┌─ main.clm:3:25
  1 │  int scale(int* restrict out, int n);
    │                          --- first declared here
  2 │
  3 │  int scale(int* restrict dst, const int n) {
    │                          ^^^ named `out` in the first declaration
```

The names are not in the type of the function: a `Ty.signature` has only the types of the parameters, and `Elaborate.param` leaves out the `const` of `n` as well. So what a caller sees besides the types is kept beside the signature, in the `params` of `Interface.function_`:

```
signature   int(int* restrict, int)
params      Declared_in_clam [ Some "out"; Some "n" ]
```

`add_symbol` keeps the first declaration of each name, and compares each later one with it, first the types and then the rest (`Function_declarations.disagreements`). The `constexpr` of the two is compared there too.

What the `.clmi` declares is in the file's values from the start, as if the `.clm` had declared it first. Its spans are of the `.clmi`, which is another file, so they are not in the value. The state has them in `params_at` for what this file declares first, and a function that is not there is one of the `.clmi`. Its mistake then has a note in place of a `-----`:

```
error: `scale` redeclared with a different name for a parameter
    ┌─ lib.clm:1:25
  1 │  int scale(int* restrict dst, const int n) {
    │                          ^^^ named `out` in the first declaration
    = note: the first declaration is in the `.clmi`
```

A function of a C header is `Declared_in_c`, and only its type is compared, as in C. That type has the `restrict` that all the declarations in the headers have.

A member of a module type is the first declaration of the function of a module that is given the module type, as a `.clmi` is of its `.clm`. So `Matching.match_function` compares the two in the same way, once their types agree, with `Function_declarations.first_name_difference`:

```c
module type Getter { int get(int* restrict out, int n); }

module counter {
    int get(int* restrict out, int count) { return *out + count; }
}

module viewed : Getter = counter;
```

```
error: `get` does not name its parameters as in the module type
    ┌─ main.clm:7:26
  7 │  module viewed : Getter = counter;
    │                           ^^^^^^^ parameter 2 is `n` in the module type, and `count` in the module
```

It is the same for a functor's argument, a module with its own module type, as `module m : Getter { ... }`, and a module that a `.clmi` declares with one. Only the values of the two modules are compared, which have the `params`, and never the bodies. A module type in another file, as `getters::Getter`, is read from that file's `.clmi` with its `params`. The error is at the place where the module is given the module type, as the other errors of `Matching` are (`Mismatch.Param_name`), since an entity of a module has no span. One difference is shown for each function.

### A module's function can leave out a `restrict` that its module type has

A function of a module matches a member of its module type if its type is a subtype of the one there (`DESIGN.md`, "A module's function can leave out a `restrict` that its module type has"):

```c
module type Getter { int get(int* restrict out, int n); }

module type Plain { int get(int* out, int n); }

module loose {
    int get(int* out, int n) { return *out + n; }
}

module strict {
    int get(int* restrict out, int n) { return *out + n; }
}

module viewed : Getter = loose; // fine
module dropped : Plain = strict; // error
```

```
error: `get` does not have the type that the module type gives it
    ┌─ main.clm:14:26
 14 │  module dropped : Plain = strict; // error
    │                           ^^^^^^ expected `int(int*, int)`, found `int(int* restrict, int)`
```

`Matching.match_function` and `implement` in `lib/interface/interface.ml` both ask `Ty.is_subtype` (see "One function says what is a subtype"). In its `Exactly` mode, for the members of two module types that must be the same, `Matching` still asks `Ty.signatures_agree_with`.

A `.clm` can declare a function of its `.clmi` more than once, and those declarations agree exactly with each other, as in any file. So `implement` keeps the first of them in `first_in_implementation`, and compares each later one with it by `agree`, as well as with the `.clmi` by `implements`:

```c
// lib.clmi
int twice(int* restrict out, int n);
```

```c
// lib.clm
int twice(int* out, int n); // converts to the `.clmi`: kept as the first here

int twice(int* restrict out, int n) { // converts to the `.clmi`, but does not agree with the first here
    *out = 2 * n;
    return n;
}
```

```
error: `twice` redeclared with a different type
    ┌─ lib.clm:3:5
  3 │  int twice(int* restrict out, int n) { // converts to the `.clmi`, but does not agree with the first here
    │      ^^^^^ previously declared as `int(int*, int)`
```

The value in the file's values stays the one of the `.clmi`, so a use of `twice` in the `.clm` has the type that every other caller sees.

### A qualifier that no caller or body can see is a warning

```c
extern int count(const int n);
extern const int twice(int n);
```

```
warning: `const` on a parameter has no effect in a declaration without a body
    ┌─ main.clm:1:18
  1 │  extern int count(const int n);
    │                   ^^^^^ only the body can see this
warning: `const` on the result of a function has no effect
    ┌─ main.clm:2:8
  2 │  extern const int twice(int n);
    │         ^^^^^ the result is a value, not a place
```

The elaborated type has already lost these qualifiers, so `Interface.function_` looks at the written one, and points at the token to remove (`Qualifiers_without_effect.param` and `result`).

A function type has no body, so the same holds for a parameter of one, with its own message, and for its result:

```c
int call(void(const int)* cb, const int(int)* f) {
    cb(1);
    return f(2);
}
```

```
warning: `const` on a parameter of a function type has no effect
    ┌─ main.clm:1:15
  1 │  int call(void(const int)* cb, const int(int)* f) {
    │                ^^^^^ a function type has no body
warning: `const` on the result of a function has no effect
    ┌─ main.clm:1:31
  1 │  int call(void(const int)* cb, const int(int)* f) {
    │                                ^^^^^ the result is a value, not a place
```

`Elaborate.signature` asks for these, as it makes the type. A `restrict` on a parameter of a function type is no warning, as it is a part of the type. A qualifier that comes with a typedef of a C header is not written there, and is no warning. A type that is reported as wrong gets no warning as well, as for `int restrict wrong()`, where `int` cannot be `restrict`.

### An abstract type is only known to its own module

`Ty.Abstract` is a type seen from outside the module that defines it, and has that type's symbol. It equals only itself.

```c
// stack.clmi
type Stack;
int depth(Stack* stack);
```

```c
// stack.clm
type Stack = struct { int depth; };
int depth(Stack* stack) {
    return stack.depth;
}
```

| The parameter of `depth` | is a pointer to |
|---|---|
| in a module that includes `stack` | an `Abstract` |
| in `stack.clm` | the `Struct` |

While a `.clm` is read, each type that its interface declares abstract gets its definition. A substitution (`real` in `interface.ml`) puts the definition in the types that the interface gave. Nothing after `Interface.read` meets one of the module's own abstract types.

One that the `.clm` does not define has been reported by `Modules`, and becomes `Error`.

A module that `stack.clm` includes can have an `Abstract` of `stack` in it too, as its `.clmi` can include `stack`:

```c
// log.clmi
module stack = #include "stack";
void print(stack::Stack* stack);
```

So `substitute_all` does the same to everything that was included, and `Interface.read` returns it beside the file's own types. In `stack.clm`, `log::print` takes a pointer to the `Struct`.

Only a module that has seen `stack.clmi` can have something of `stack`. So for a file whose module has no `.clmi`, and for a `.clmi` itself, this is skipped, and what was included stays as it is. Going through all of it for each file made a program of 2000 modules take seconds. For the same reason a type of another module gets its place in `progress` only when something asks for it (`progress_of`).

### A file finds only the types of what it reaches

The driver keeps one table of the types of every module and every import of C headers read so far, with the prelude, and gives it to `Interface.read` (`Known_types` in `lib/driver`). Each module and each import is added to it once. A file still finds nothing but what it includes, what those include, and so on, and the C headers that they and the file import. Here `box.clmi` needs the members of `point::Point`, and reaches `point` only through `shape`:

```c
// point.clmi
type Point = struct { int x; int y; };
```

```c
// shape.clmi
module point = #include "point";

type Corner = point::Point;
```

```c
// box.clmi
module shape = #include "shape";

type Box = struct { shape::Corner low; shape::Corner high; }; // `point::Point` by value, reached through `shape`
```

```c
// main.clm
module box = #include "box";

int main() {
    box::Box b = { { 0, 0 }, { 2, 3 } };
    return b.high.x * b.high.y - 6;
}
```

A type of Clam is found by its symbol. A file has a symbol only from a module that it reaches, and the symbols of a module are its own, so the rest of the table is never looked at. What a file reads of modules of Clam is then the same wherever it is included from, and does not depend on a module that only its sibling includes (test case `types/interface_sees_what_its_includes_reach`). OCaml does the same: it keeps one table of the interfaces that were loaded, and finds one by the name of its module. That is also why the language server can keep what it read of an interface for the next check ([interface_artifacts.md](interface_artifacts.md)).

A table for each file, of only what it reaches, was the alternative. Each module kept what it reached, joined from what its includes reached. A file that includes many modules then joins many tables that are mostly the same one. In a chain, where each module includes the one before it and `main` includes them all, that is quadratic: 0.7 M words more for 200 modules (`scaling/modules`).

What goes through the whole table keeps only what belongs to the file (`is_own` in `Interface.read`), or makes an index that is asked by symbol (`Real_values`). Two files are given only what they reach (`Known_types.reached`), as `Interface.read`, `Check` and `Lower` go through all the types that they are given there:

- the `.clm` of a module that has a `.clmi`, with what its `.clmi` reaches, as `substitute_all` changes all of it
- another module whose functors are checked for their Core, as `Lower.functors` makes the structs that it knows into Core

C headers are the exception. A struct has one symbol in all imports, as it has one key, and a file knows its body only if an import that it reaches gives it. A struct that the headers of a file only declare has no size there, also if a module read before it imports a header that defines the struct (test cases `types/header_struct_defined_by_sibling_before` and `_after`). So each module also keeps the structs that the imports it reaches name and none of them gives a body, and the file is given the table without those bodies. [c_headers.md](c_headers.md), "A file knows the bodies of structs that its own headers define", has an example.

A function of a C header has one symbol too, and a `restrict` on a parameter only where every declaration that the file reaches has it. Where two imports disagree on that, the file is given the function as the imports that it reaches declare it (test cases `types/restrict_in_c_header_sibling_before` and `_after`). [c_headers.md](c_headers.md), "A function has the `restrict` on a parameter that all its declarations have", has an example.

The checks of other modules' functors are given what that module reaches. Only `Mono` and the C see the whole program, and they need no more than this. The Core of the functors of a file has the bodies of the structs that they use, as the check of that file knew them, and `Mono` takes what an abstract type of a `.clmi` is from its `.clm`. So `main.c` can have the body of a struct of C that `main.clm` cannot name.

### So is a module that the interface only declares

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point p) {
    return p.x + p.y;
}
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
int total(shape::Point* p) {
    return s::sum(*p);
}
```

The interface was read first, and gave `total` a pointer to the `Point` of `lib::s`. In `lib.clm` that is the `Point` of `shape`. Two structs are the same if they have the same id, so the one has to be replaced by the other:

| | from `lib.clmi` | in `lib.clm` |
|---|---|---|
| `s::Point` | the struct `lib::s::Point` | the struct `shape::Point` |
| `total` | `int(lib::s::Point*)` | `int(shape::Point*)` |

- `Defined_modules` knows which is which. It does not compare the members, and finds a struct by the name of its type. It is asked while the types of the file are still being read, as `type Row = s::Point[4];` in the `.clm` needs one.
- Whether `shape` fits `Shape` is still for `Matching`. It is given the left column for `s` (`as_declared`). With the right one it would compare `shape` with itself.
- Other modules go on with the left column.

`Elaborate` rejects an abstract type where a size is needed. A parameter or a result can have one, since an interface may declare such a function. So `Check` rejects defining and calling such a function in another module:

```c
module stack = #include "stack";
type Holder = struct { stack::Stack s; };
```

```
error: the size of `Stack` is not known
    ┌─ main.clm:2:24
  2 │  type Holder = struct { stack::Stack s; };
    │                         ^^^^^^^^^^^^ abstract type
    = note: only `stack.clm` knows its definition
    = help: use it behind a pointer: `Stack*`
```

An abstract type of a module type has no `.clm` that knows it, so the note is another one. `Symbol.owner` tells the two apart:

```c
module type Ord {
    type Key;
    type Pair = struct { Key first; };
}
```

```
error: the size of `Key` is not known
    ┌─ main.clm:3:26
  3 │      type Pair = struct { Key first; };
    │                           ^^^ abstract type
    = note: the module type does not say what it is
    = help: use it behind a pointer: `Key*`
```

### C passes no array by value, and nothing of size 0

Clam does, so what is shared with C needs a check. It comes in two steps:

1. While the declarations are read, the type of each parameter, result and variable of an `extern` declaration is noted (`share`).
2. When the members of every struct are known, [`Passed_to_c`](../../lib/interface/passed_to_c.mli) looks at each: at the type itself if a function takes or returns it, and at what the function types in it take and return.

```c
extern int first(int[4] xs);
type Handler = struct { void(int[4])* call; };
extern void install(Handler* handler);
extern void remove(Handler* handler);
```

```
error: C cannot take or return an array by value
    ┌─ main.clm:1:18
  1 │  extern int first(int[4] xs);
    │                   ^^^^^^ has type `int[4]`
    = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
    = help: use a pointer: `int[4]*`
error: C cannot take or return an array by value
    ┌─ main.clm:3:21
  3 │  extern void install(Handler* handler);
    │                      ^^^^^^^^ leads to the member `call` of `Handler`, whose type is `void(int[4])*`
    = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
    = help: use a pointer: `void(int[4]*)*`
```

`install` itself is fine, so the message names the member that has to change. `remove` is not reported: it is the same mistake. `Passed_to_c` looks at each struct once in the whole file, at the first declaration that leads to it. This also keeps it linear, where many declarations lead to the same large structs.

The same for a value of size 0:

```c
type Empty = struct {};
extern int take(int before, Empty empty, int after);
```

```
error: C cannot take or return a value of size 0
    ┌─ main.clm:2:29
  2 │  extern int take(int before, Empty empty, int after);
    │                              ^^^^^ has size 0
    = note: standard C has no type of size 0, and an empty struct has size 1 in C++
    = help: use a pointer: `Empty*`
```

This has to wait for the members, as an `Empty` has size 0 only if nothing in it takes space (`Value_facts.has_size_zero`).

An argument for the `...` of a C function is checked at the call (`variable_argument`). A struct in the body of a functor can get size 0 when the functor is applied, and that is found after `Mono`: see [mono.md](mono.md), "An application can pass a value of size 0 to `...`".

A type that is hidden here is rejected in the same places, with the error that every other use by value gets (`Elaborate.incomplete`). There are two exceptions, where another file knows the type (`has_unknown_size`):

| where the `extern` is | which hidden types it can take | who checks it |
|---|---|---|
| `lib.clmi` | those that `lib.clm` defines, also as `module s = impl;` for a `module s : Has;` | `lib.clm`, at the definition (`defined_for_c`) |
| a module type | all | the module that is given the module type, at its own `extern` |

```c
// lib.clmi
type Buffer;
extern void fill(Buffer buffer);
```

```c
// lib.clm
type Buffer = int[4];
```

```
error: C cannot take or return an array by value
    ┌─ lib.clm:1:15
  1 │  type Buffer = int[4];
    │                ^^^^^^ has type `int[4]`
    = note: `fill` in `lib.clmi` passes `Buffer` to C
    = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
    = help: use a pointer: `int[4]*`
```

So `lib.clm` is never wrong because of a module that it has not heard of: `extern void fill(lib::Buffer buffer);` in `main.clm` is an error there, whatever a `Buffer` is.

### Two declarations of one C symbol are compared where they meet

`a.clm` has `extern int abs(int n);` and `b.clm` has `extern long abs(long n);`. Neither sees the other, so only a module that includes both can find the mistake. `Interface` reads one file, and is not told what each include brings. So [`Externs`](../../lib/externs/externs.mli) does this after it:

1. `Interface.read` gives the `extern` declarations of the file, each with its place.
2. The driver keeps for each module which ones it sees: `a::abs` for `a`, and `a::abs` and `b::abs` for a module that includes both.
3. `Externs.check` puts those with one name together, and compares their types as the module knows them.

A trap is that every module further up sees the two as well, and would report them again. So one that an included module has reported is left out. But a `.clm` can know more than what it includes: where `lib.clmi` has an abstract `Time`, `lib.clm` knows that it is a `long`. A difference that only shows then has not been reported by anyone. So the check asks whether the types differed as the others knew them, and not only whether another module saw both.

### The types of an instance are made from those of the module type

```c
module type Ord {
    type Key;
    type Pair = struct { Key* first; Key* second; };
    int compare(Pair* pair);
}
module type Ints = Ord<Key = int>;
```

- The types in a refinement are those of `S` with other symbols and bodies in them (`substitution`, which `Ty.substitute` applies to a type and `Ty.substitute_body` to the members of a struct). So `S` can be from another module, whose syntax is not looked at.
- The members of a body in an instance are made when those of all the written ones are known (`Elaborate.instantiate`).

Here `Key*` becomes `int*`, and the `Pair` of `Ints` is another struct, with two `int*` in it.

No value has the type `Pair` of `Ord` or of `Ints`, only one of a module that has this module type. So the bodies of a module type have the owner `Module_type`, and `Lower` leaves them out of Core.

### A module is compared with its module type when every type is known

```c
// ints.clm
type Item = int;
Item one = 1;
Item* first() {
    return &one;
}
```

```c
// main.clm
module ints = #include "ints";
module type List {
    type Item;
    long* first();
}
module m : List = ints;
```

`Modules` has found that `ints` has an `Item` and a `first`. Whether their types are those that `List` asks for is for `Matching.run`:

1. `m` is an instance of `List`, so `m::Item` is an abstract type of its own, and `m::first` returns a `long*`.
2. `m::Item` is abstract, so any type will do. It stands for `int` from here on.
3. `m::first` must have the type of `ints::first`, with `int` for `Item`. It does not:

```
error: `first` does not have the type that the module type gives it
    ┌─ main.clm:6:19
  6 │  module m : List = ints;
    │                    ^^^^ expected `long*()`, found `int*()`
```

- A struct or an enum of `m` stands for the one of `ints` with its name. The two must have the same members, or enumerators with the same values.
- The types must agree exactly. Where an `int` is asked for, a `char` will not do, as nothing converts it when the program runs.
- What each thing of `m` stands for is kept (`realized`), as a module that uses `m` needs it too. `Check` never looks at it. So to it `m::Item` is not an `int`, and `int* p = m::first();` is an error.

- A module type inside `List` is compared in the same way, with one inside `ints`. It is a comparison of its own (`match_module_types`): around it, `m::Item` stands for `int`, and in it each abstract type stands for the one of the same name. The latter is forgotten afterwards, as `List` can have two names for one module type where `ints` has two module types.

`Matching` finds the first difference as a value, a `Mismatch.t`, and `Mismatch` makes the message from it.

### A type that the module type defines can be given too

```c
// shape.clm
type Point = struct { int x; int y; };
```

```c
// main.clm
module shape = #include "shape";
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point* p);
}
module type Same = Shape<Point = shape::Point>;
```

Without the `<...>`, an instance of `Shape` has a `Point` of its own. Here it has that of `shape`: `sum` in `Same` takes a `shape::Point*` (`given_body`).

The two must have the same definition. That can't be checked when the instance is made, as the members may not be known yet. So `Matching.given_types` does it later, in the way of `module m : S = a;`. If `shape` had `long y;`:

```
error: `Point` is not defined as in the module type
    ┌─ main.clm:6:20
  6 │  module type Same = Shape<Point = shape::Point>;
    │                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^ has another definition
    = note: `y` is `int` in the module type, and `long` in the type given for it
```

It also finds the structs and enums inside the two. An enum in a member has enumerators, and in `Same` they are those of `shape`.

### The type of a functor's parameter has a size

```c
module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module search(elem : Ord) {
    bool same(elem::Key a, elem::Key b) { return elem::compare(a, b) == 0; }
    bool equal(elem::Key a, elem::Key b) { return a == b; }
}
```

`elem::Key` is an abstract type, as `Key` is not given. But it can be held by value, as the code of `search` is made only when it is applied, and by then the type is known. So `Elaborate.incomplete` looks at the owner of an abstract type: one of a `Parameter` is complete.

Nothing else is known of it. It is not a number, a pointer or a struct, so all that can be done with a value is to copy it, and to give it to a function that takes one:

```
error: cannot apply `==` to `Key`
    ┌─ main.clm:7:51
  7 │      bool equal(elem::Key a, elem::Key b) { return a == b; }
    │                                                    ^^^^^^ expected numbers, `bool`s, or pointers
```

- `module hidden : Ord = elem;` in the body makes another type, `hidden::Key`, which is only behind a pointer.
- The check that a type is not too large counts nothing for an `elem::Key`, so it finds only what is too large for every argument. The rest is checked at each application, below.
- The body cannot declare anything `extern` (`Modules` reports it). An `extern` function in a module type can take one by value. The type could turn out to be an array or to have size 0, which C does not pass, but the module that has the function declares it `extern` itself, and is checked there.

### An application gets its types from the functor and the arguments

```c
// main.clm
module int_ord = #include "int_ord";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };

    bool holds(Cell* c, elem::Key k) { return elem::compare(c.key, k) == 0; }
}

module a = cell(int_ord);
```

`Interface` replaces each symbol in the types of the body (`substitution`):

| In `cell` | In `a` |
|---|---|
| `elem::Key` | `int`, the `Key` of `int_ord` |
| `Cell` | the `Cell` of `cell(int_ord)`, with an `int key` |
| `holds` | `bool(a::Cell*, int)` |

- A module type can define a struct for the parameter. In the body that is a struct of its own, and in `a` it is the one of the argument. `body_of_argument` finds that by comparing the types of the two modules.
- The interface of `main` has the types of `cell(int_ord)`, though `Cell` is written in the functor. A module that includes only `main` needs them.
- An application in the body of another functor is one of the parameters, as `cell(elem)`, and of the arguments in each application of that. The second can need a type of the first, so the instances are defined with those that they need before them (`first_to_define` in `elaborate.ml`).
- If the `.clmi` declares `module s : Ord;` and the `.clm` defines it as `int_ord`, `cell(s)` is `cell(int_ord)` there. What other files made with `s` is added under both ids (`with_real_applications`).

### A type that an application makes can be too large

```c
// bytes.clm
type Key = struct { char[1000000000] all; };
```

```c
// main.clm
module bytes = #include "bytes";

module type Any {
    type Key;
}

module many(elem : Any) {
    type Keys = struct { elem::Key[2000000000] all; };
}

module large = many(bytes);
```

Nothing is wrong with `Keys` in the body, as an `elem::Key` can be small. So the error is at the application:

```
error: type is too large
    ┌─ main.clm:12:16
 12 │  module large = many(bytes);
    │                 ^^^^^^^^^^^ makes `bytes::Key[2000000000]`, which has too many elements
    = note: an element has 1000000000 bytes
    = note: a type must be smaller than 2^60 bytes, as some C compilers accept nothing larger
```

- `Interface.check_sizes` goes through the types, functions and variables that the functor shows, and gives each array in them to `Elaborate.check_instantiated`. The members of a struct are looked at when the instance of it is made.
- An array is compared with the one in the functor. If that is too large already, it was reported there.
- One mistake is reported once: at the first of two applications to the same argument, and not again for a type that has the one that is too large in it.
- Only a functor application needs this. In a module type, an abstract type has no size and cannot be in an array, so neither `S<Key = T>` nor `module m : S = a;` makes a larger type than the ones that are written.
- What is in the functions of the functor, or is not shown by its module type, is not looked at here. A change there would then be an error in a module that sees only the interface. It is found when the code of the application is made ([mono.md](mono.md), "A type that only the code has can be too large").

### What the body of a functor inherits has the types of the body

```c
// main.clm
module type Ord {
    type Key;
}

module type CellOf {
    type Cell;
    type Pair = struct { Cell* first; Cell* second; };
    int sum(Pair* pair);
}

module cell(elem : Ord) : CellOf {
    type Cell = struct { int count; };

    int sum(Pair* pair) { return pair.first.count + pair.second.count; }
}
```

There are two instances of `CellOf` ([modules.md](modules.md), "The body of a functor starts from its module type"). `functor_ascription` gives them different types for `Cell`:

| | The `first` of its `Pair` |
|---|---|
| inherited by the body | a pointer to the struct `Cell` of the body, so `pair.first.count` is fine |
| seen by who applies `cell` | a pointer to an abstract `Cell` |

For the first, `defined_by_body` pairs each name of `CellOf` with what the body has for it. The second is compared with the body by `Matching`, as `s` is with `a` in `module s : S = a;`. So a wrong type is reported at the module type:

```
error: `count` does not have the type that the module type gives it
    ┌─ functor_with_module_type_mistakes.clm:25:34
 25 │  module other_types(elem : Ord) : S {
    │                                   ^ expected `int`, found `long`
```

This one is from `test/cases/types/functor_with_module_type_mistakes`.

### A user's application is the definition's in the `.clm`

```c
// coll.clmi
module type CellOf { type Cell; Cell* only(); }
module cell(elem : { type Key; }) : CellOf;
```
```c
// user.clm
module coll = #include "coll";
module int_key = #include "int_key";
module a = coll::cell(int_key);
```
```c
// coll.clm
module user = #include "user";
module int_key = #include "int_key";
module cell(e : { type Key; }) {
    type Cell = struct { int count; };
    Cell the_only = {};
    Cell* only() { return &the_only; }
}
module b = cell(int_key);
int count(b::Cell* cell) { return cell.count + user::a::only().count; }
```

If the `.clmi` declares a functor and the `.clm` defines it, there is one more thing to compare and one to translate.

- **Compare** (`check_functor`). `elem` has to be right as an argument for `e` (`Matching.arguments`). Then the types of the definition, with `elem` for `e`, are compared with the declared ones (`Matching.functor_definition`). [Inherited_parts](../../lib/interface/inherited_parts.mli) looks for a type of `elem` that the body inherits something with, and that `e` has not.
- **Translate** ([Defined_functors](../../lib/interface/defined_functors.mli)). `user.clm` was read with `coll.clmi` alone, so there `user::a::Cell` is the abstract `Cell` of `cell(int_key)`. In `coll.clm` it becomes the struct, and so it is `b::Cell`. That is done where any type of an included file is read, as for a module that the `.clmi` declares with `module s : S;`.

The second also has to work if no file has the application. Say `user.clm` has a functor that applies `cell`, and `coll.clm` applies that:

```c
// user.clm
module coll = #include "coll";
module index(key : { type Key; }) { module cells = coll::cell(key); }
```
```c
// coll.clm
module user = #include "user";
module int_key = #include "int_key";
module cell(e : { type Key; }) {
    type Cell = struct { int count; };
    Cell the_only = {};
    Cell* only() { return &the_only; }
}
module theirs = user::index(int_key);
int count() { return theirs::cells::only().count; }
```

| Step | The type of `theirs::cells::only` |
|---|---|
| `user.clm` says, for `cells` | `cell(key)::Cell*()` |
| in `index(int_key)`, `key` is `int_key` | `cell(int_key)::Cell*()` |
| the definition of `cell` says | a pointer to the struct, `count` and all |

[Nested_applications](../../lib/nested_applications/nested_applications.mli) does the middle step, also through several functors, and `Defined_functors.in_application` puts the last one after it. `Mono` has the same question for the types of Core, and uses the same library ([mono.md](mono.md)). If the file defines no functor of its interface, all this is left out, as the abstract type is then all that it knows. Only for what a functor of a parameter makes in the body of the functor around, as `c::sorted(elem)` for the `c` of `outer`, does `Interface` always ask it: the application of `a::inner` alone does not say what `c::sorted` is in `a`.

A functor of a module that has a module type in the `.clm` itself, as `c::sorted` after `module c : Collections = coll;`, is compared with its definition too, but is no translation (`is_sealed`). Its types are its own in this file as well. If the `.clmi` has `module c : Collections;`, then that line in the `.clm` makes `lib::c::sorted(int_key)::Set` of another file the `Set` of this `c`, and not the one of `coll::sorted(int_key)`. With `module c = coll;` it is that of `coll`.

The body also inherits types that name something of `elem`, and there they need what `e` has. An abstract `elem::Key` becomes `e::Key`. But `e` can have an abstract type where `elem` has a struct, so not only the parts of a type are replaced. [Parameter_types](../../lib/interface/parameter_types.mli) also finds a name that stands for a whole type:

| The parameter `elem` | The parameter `e` | `elem::T*` in what is inherited |
|---|---|---|
| `type T;` | `type T;` | `e::T*` |
| `type T = struct { int x; };` | `type T;` | `e::T*`, abstract in the body |
| `type T = struct { int x; };` | the same | a pointer to the struct of `e` |
| `type T = struct { int x; }[2];` | `type T;` | `e::T*`, as the struct alone has no name |
| `type T = long;` | anything, or no `T` | `long*`, as nothing in the type is of `elem` |

An application then puts the type of its argument for `e::T`, as for any other type in the body. The other way was to keep the struct of `elem` in the body. Then `cell(int_key)` would have one member type in `coll.clm` and another in `user.clm`, though it is one type.

The struct of `user::a` is made in `coll.clm` only to know its members. If it is too large, that is an error of `user.clm`, at its application (`Elaborate.checked_in`). If `coll.clm` has an application to the same arguments, as `b` is, it is an error there too.

If the `.clm` defines the functor as another one, `module max = impl::max;`, then what `impl::max` makes of the parameters is compared with the interface in the place of a body (`defined_by_another`). The parameters are the arguments of that application. A functor that a module type declares is compared in the same way, for what the module that has it knows of its own types (`known_within`). If that is the module type of a parameter, `Interface` keeps the result with the application (`given_functor`), as `Mono` needs it.

### An argument is compared with its parameter

`Matching.arguments` does this in order, as the module type of a parameter can use those before it. In `module two(a : Ord, b : Ord<Key = a::Key>)`, the `Key` of `b` has to be an `int` once `a` is `int_ord`:

```
error: `Key` does not have the type that the module type gives it
    ┌─ main.clm:46:26
 46 │  module b2 = two(int_ord, text_ord);
    │                           ^^^^^^^^ expected `int`, found `const char*`
```

`Argument_type` then looks at each type that the module type leaves open. The body was checked without knowing it, and may hold and assign one by value. So its size has to be known, and nothing in it can be `const`. What the functor makes gets `Error` in the place of a type with no size, as a struct with a function in it could not be laid out (`substitution`). The error above is from `test/cases/types/functor_applied_mistakes`, as is this one:

```
error: `Key` in this argument cannot be assigned
    ┌─ main.clm:43:18
 43 │  module a8 = cell(id_ord);
    │                   ^^^^^^ its `Key` is `id_ord::Key`, which has something `const` in it
    = note: the body of the functor can assign to a `Key`
```

A `static` variable of a C header that can change, or a plain `static` function, cannot be given to a functor (`check_static_arguments`). [c_headers.md](c_headers.md) says why, under "A `static` variable or function has a copy in each C file".

### What the machine and the prelude give

- `Target` has what the machine decides: the sign of `char`, which types `int64_t` and `wchar_t` are, and the format of a `long double`. The only target is the machine that the compiler was built for.
- `Prelude` has the names that every module has without an include, such as `size_t`. `Modules.lookup` finds them where the module has no such name, and `Interface.prelude` has their types.

## Check

### The body of a functor is checked where it is written

`Check` goes through the functions of a functor as through those of the file, with the names that the body sees (`Modules.written_functor`). So a mistake is reported once, for whoever wrote the functor, and also if nothing applies it.

A struct or an enum that is written in a function of the body belongs to the functor, as those at the top of the body do (`State.owned_by`). It can have a member of a type of a parameter, whose size is not known yet.

The functions and variables are kept apart in the result (`Typed.functors`), as there is no code for a functor by itself. The language server uses them, and `Lower.functor_` makes the Core of a body for `Mono`.

A module that applies the functor of another file needs its body, but not the other functions there. `Check.functors_of` checks only the bodies of functors. A constant in them can call the `constexpr` functions of that file, which were checked when its types were read.

### A mistake is reported once

What was reported becomes `Typed.Invalid` or `Invalid_stmt`, and nothing is reported about those again. The type of an `Invalid` is `Error`, which agrees with every type.

### A type is required, or it is found

An expression is checked against a type (`Expression.expr`), or its type is found (`Expression.infer`).

```c
long scale(int n) {
    long big = n;
    auto twice = n * 2;
    return big;
}
```

A `long` is required of the first `n` and of the last `big`. For `n * 2` the type is found. Where the types differ, there are two ways to go from one to the other:

| Node | What it does | When it is added |
|---|---|---|
| `Convert` | makes another number | between any two types of numbers, and for some casts |
| `Coerce` | sees the same value as another type | where `Ty.coerces` allows it, as from `int*` to `const int*` |

`==`, `!=` and `?:` do the same to one operand.

## Check: types and places

### An expression is in a place, or is only a value

`locate` finds which. Reading, assigning to and taking the address of an expression all go through it.

| | in a place | only a value |
|---|---|---|
| examples | a variable, a member or element of one, what a pointer points to | `make()`, `make().x` |
| read it | a `Load` of the place | the value itself |
| assign to it | the place, with nothing `const` in it | an error |
| take its address | `Address_of` the place | an error |

What is assigned to must have nothing `const` in it, also not in a member (`Value_facts.is_assignable`):

```c
type Size = struct {
    const int width;
    int height;
};

void g(Size a, Size b) {
    a = b;
}
```

```
error: cannot assign to a `const` value
    ┌─ main.clm:7:5
  7 │      a = b;
    │      ^ `Size` has a `const` member
```

A place that is read or assigned to is a `Typed.accessed`, which has the slot too. There are two reasons:

- `volatile` is for `Lower`.
- An array that converts to a slice is pointed to where it is. The slice must not lose a `const`, or the `restrict` of the elements (`source` in `expression.ml`).

A place that is only pointed to has no such mark.

### A function is a pointer to it when it is used as a value

A function is located as `Function_at`, with a pointer to it, which is its value. `Typed.Call` has a pointer to call, and for a function's name that is a constant.

### What can be indexed

`Typed.sequence` has three kinds:

| | | Length |
|---|---|---|
| `In_array` | an array in a place | known when compiling |
| `In_slice` | a slice | kept in the slice |
| `At_pointer` | a pointer | not known, so the index is not checked |

An array that is converted to a slice becomes a `Part` with no bounds, the same as `xs[..]`.

### A member can be in an anonymous one

```c
type Value = struct {
    int kind;
    union { int whole; float real; };
};
float f(Value v) {
    return v.real;
}
```

`find_member` gives a member with the anonymous members that it is in, and `.` goes through each. `Ty.find_member` looks for it. `Ty.member_names` lists all that it can find, in the same walk, for a completion in an editor. In Core this is `v._1.real`, where `_1` is the union.

A bit-field is a `Ty.member` with `bits`:

- One with no name is padding. It has an index, but is left out of `Ty.members`.
- `bits` has the type that C is given, whose sign can be another than the member's. C compilers have an enum with no fixed type and no negative value be unsigned there (`in_bits` of `Ty.enum`).

A member that its packing leaves unaligned has `is_unaligned`. Nothing in it can be pointed to, unless its type can be at any address (`is_unaligned` in `expression.ml`).

### Each name of a member is noted, for an editor

Only the check knows which `real` the `real` of `v.real` above is, as it needs the type of `v`. So when it finds a member, it notes the name with the body and the index of the member (`State.name_member`), and `Typed.t.names` has these. When `Elaborate` reads the members of a body that is written, it notes where the name of each is: `Interface.read` gives those of the top level in `noted`, beside the interface, and those of a body in a function are in `Typed.t.names` too. `noted` also has the names of each path that `Interface` looks up in a type or a constant, as `shape` and `Point` in `int area(shape::Point* p);`.

This is done in every compile, though only an editor and `clam-scip` read it ([semantic.md](semantic.md), "A member is what the check found from the type"). So it is only a cons for each name. The driver makes a table of a file from the list only when an editor asks for it (`Driver.file.named`).

### A name that no member has is noted with the type that it was looked for in

For `p.z`, where `p` is a `Point*`, the check reports that there is no member `z`, and notes `z` with `Point*` (`State.note_unknown_member`, and `unknown_members` of `Check.checked_module`). A completion in an editor lists the members of that type ([semantic.md](semantic.md), "A member is offered from the type that the checker looked in"). It is done for every `.` where no member is found: also for a `Point*? p`, where the error is that `p` can be null, and for a method call.

A variable with no value yet is reported, and is an `Error` to what is around it. Its type is kept beside that (`Without_value` in `expression.ml`), through members, elements and a `*`, only for the note:

```c
type Line = struct { Point from; Point to; };
int f() {
    Line line;
    return line.from.z;     // an error for `line` only, and `z` is noted with `Point`
}
```

It does not read the members of a struct that nothing has needed yet, as that could report a cycle which is not reported otherwise. A compile of code with no error notes nothing.

### The type of each local is given too

The check also gives the type of each parameter, variable and name that a `case` binds (`Typed.t.locals`), for a summary in an editor. That is the map that it keeps anyway as it checks (`State.locals`), so it costs nothing more.

## Check: numbers and conversions

### Arithmetic is C's, and is written out

```c
double area(int w, float h) {
    return w * h;
}
```

```
 Convert : double                       for the return
   Arith Mul : float
     |-- Convert : float                the usual arithmetic conversions
     |     Load (Variable w) : int
     +-- Load (Variable h) : float
```

- `Expression.promote` makes the integer promotions.
- `usual_conversions` brings two operands to the type that `Ty.common` gives. A shift only promotes each operand.
- Every conversion is a `Convert`, also those that an assignment or an argument makes (`Expression.require`). So nothing after `Check` has to know the rules.
- The conversion of a literal is folded into it: `double d = 1;` has a literal 1.0.
- `+=` and the like have the type that they are computed in beside the type of the target. For a `char a`, `a += 1` is computed in `int`. `++` and `--` promote the target.

`Integer.t` is every integer type of C, with its width, its sign and the values it has. Two are one type only if C says so, so `long` and `long long` are two. Values are arbitrary-precision (`Z.t`), in literals and in constants. They are checked or wrapped to the type after each operation.

`Floating.t` is `float`, `double` or `long double`, and the last says which format the target has it in. A `Floating.value` is exact, as an OCaml `float` could not hold one of 80 or 128 bits. Each operation rounds its result once to the type.

### A constant that does not fit is rejected

```c
void f() {
    unsigned char c = 300;
    int big = 1e30;
}
```

```
error: constant does not fit in `unsigned char`
    ┌─ main.clm:2:23
  2 │      unsigned char c = 300;
    │                        ^^^ would become `44`
    = help: use `(unsigned char)(...)` to convert it anyway
error: constant does not fit in `int`
    ┌─ main.clm:3:15
  3 │      int big = 1e30;
    │                ^^^^ cannot be converted to `int`
```

`require` does this (`Constant.conversion`), wherever the constant is in the function. It offers a cast only if the constant has a value in the type. Operands and casts do not go through it.

### A comparison is a `Bool` inside

In C, `a < b` is an `int`. In the `Typed.t`, a comparison, `!`, `&&` and `||` are of type `Bool`, with a `Convert` to `int` around them. A condition takes that off again (`truth_in`), so that what it says of an optional is still found.

### A cast can look like something else

A cast becomes a `Convert` between numbers, or a `Coerce` between pointers. It is a `Convert` too between a pointer and an integer, and to `bool` or `void`.

The parser does not know which names are types, so some casts come as another tree:

| Written, where `T` is a type | The tree has | What `Check` does |
|---|---|---|
| `(T)(x)` | a call | makes it a cast, when `type_in_parens` finds that `T` names a type |
| `(T)-x` | a subtraction | reports it |
| `(T)(x).y` | a member of a call | reports it |

`misread_cast` finds the last two, wherever an expression is checked or located:

```c
type T = int;
int f(int x) {
    return (T)-x;
}
```

```
error: expected a value, found a type
    ┌─ main.clm:3:12
  3 │      return (T)-x;
    │             ^^^ not a value
    = help: put the operand of a cast in parentheses, as in `(T)(-x)`
```

`#to_enum` becomes a `To_enum`. `Macro.conversion` says whether a macro is one. An argument such as `f(x)`, which the parser cannot tell from a type, is read as an expression with `Type_or_expr.as_expr`.

## Check: literals and constants

### The type of a literal

| Literal | Type | Found by |
|---|---|---|
| a number | the one that C gives it | `Literal.integer_type`, for an integer |
| a character | that of one unit of the string with its prefix, or `int` without a prefix | `Text.single_unit` |
| `"hi"` | a slice of its units | `Text.units` decodes them |
| `c"hi"` | a pointer to its units | `Text.units` |

A string becomes a `Text` of its units, and its type says which of the last two it is.

### The initializer of a module's variable is evaluated

```c
int[4] table = { 1, 2, 3, 4 };
int* third = &table[1 + 1];
int[] some = table[1..];
int* past = &table[4];
```

```
error: evaluation of the initializer of a module-level variable failed
    ┌─ main.clm:4:13
  4 │  int* past = &table[4];
    │              ^^^^^^^^^ this is out of bounds
```

`Constant.eval` gives the value. It can be a struct, an array, a slice, or the address of a module's variable or of a part of one. What a check would stop at run time is rejected.

A pointer that is cast keeps its new type. An address has a path, in which `As` is the same place seen as another type, so what comes after it is looked for in that type:

```c
type A = struct { char a; char b; int c; };
type B = struct { int x; int y; };
A a = { 1, 2, 3 };
int* member = &((B*)(&a)).y;
```

```
 variable a,  path [As B; To_member y]
```

A string and a function have the type of the pointer beside them.

### A call of a `constexpr` function runs on its Core

Where a constant is needed, a call of a `constexpr` function runs at compile time: in a type, in the initializer of a `constexpr` constant or of a module's variable, in a `case` label and in the index of a designator.

```c
constexpr int triangle(int n) {
    int total = 0;
    for (int i = 1; i <= n; i++) {
        total += i;
    }
    return total;
}

int ten = triangle(4); // `int ten = 10;` in the C

int main() {
    switch (ten) {
    case triangle(3): // `case 6:` in the C
        return 1;
    default:
        return triangle(ten); // a call when the program runs
    }
}
```

`Constant.eval_with` evaluates `triangle(4)` as any expression, with a function `call` for the calls in it (`State.call`). For `triangle`, that function (`Constexpr_functions.call`) does this:

1. It checks the body of `triangle`, if that was not done yet (`check` in `constexpr_functions.ml`). That happens only while the interface is read: here `ten` is checked after it, and the body was checked at its end. The body is checked as any other, and then for what a `constexpr` body must not do (`Constexpr_body`): call a function that is not `constexpr`, or name a variable of the module.
2. It lowers that one function to Core (`Lower.function_alone`). `Core_eval.bodies` has the structs, in one table for all the functions of the file.
3. It turns the arguments, `4` as a `Typed.constant`, into values of the evaluator (`Evaluated.argument`).
4. `Core_eval.call` runs the Core, which gives an `int` of 10 (see [core_eval.md](core_eval.md)).
5. `Evaluated.result` turns that into a `Typed.constant` by the type of the call, and `Check` puts it in the place of the call, as it does for any constant.

Each function goes from `Being_checked` to `Checked`, and a call of one that is `Being_checked` is a cycle. That is how a body that needs its own value is found:

```c
constexpr int itself(int n) {
    switch (n) {
    case itself(0): // error: cycle detected when checking `itself`
        return 1;
    default:
        return 2;
    }
}

int one = itself(1);
```

A body with an error is reported once, where it is written, and a call of it is not reported again. So is a body with a syntax error, which the parser has reported and not the check: `Constexpr_body.check` finds the `Invalid` parts of the tree, and the function is not lowered. A module whose names have an error, or that reaches a module with one, runs no call at all (`read_types` in `driver.ml`), as `Lower` takes only code that has none. An error in a module that it does not reach does not count ([interface_artifacts.md](interface_artifacts.md), "An error counts only for the files that reach it"). A syntax error elsewhere in the module does not stop a call, and neither does an error in another type. The limit on steps comes from `-fconstexpr-steps=N`, through `Driver.options`.

What stops an evaluation is reported at the statement in the body, with the call beside it:

```
error: evaluation of the initializer of a module-level variable failed
    ┌─ main.clm:4:12
  4 │      return n + 1; // overflows for `INT_MAX`
    │             ^^^^^ this overflows
    ·
 48 │  int overflow = next(2147483647);
    │                 ---------------- in this call
```

`Check` runs the evaluator, and not `Constant.eval` over the typed tree, so that loops, pointers and locals are done once, on Core, where they are already plain.

### A call can lead to the functions of other files

A module with no `.clmi` is its own interface, so the bodies of its `constexpr` functions are a part of that (`DESIGN.md`, "A `constexpr` function of an interface is defined there"):

```c
// low.clm
constexpr int divide(int a, int b) { return a / b; }
```
```c
// table.clm
module low = #include "low";

constexpr int ratio(int n) { return low::divide(12, n); } // `main` cannot name `low`
```
```c
// main.clm
module table = #include "table";

int[table::ratio(3)] four = {}; // an `int[4]`
int none = table::ratio(0);     // error, below
```

`main` never opens the other two files. What travels is the `Typed.fn` of each function, as it was checked in its own module:

1. The check of `low.clm` gives its checked functions (`Check.constexpr_functions`). The driver keeps them with the types of `low`, and so does `Interface_artifact`.
2. The driver gives the check of `main` a function `of_modules`, from the id of a module to the functions of its interface. Here `ratio` has the id of `table`, and `divide` that of `low`.
3. The first evaluation that calls `ratio` lowers it (`Lowered_functions.find`), with the types that `table` knows. So the Core is the same for each file that calls it, and is made once for all of them. A function that no constant calls is never lowered.
4. `Core_eval.call` runs `ratio`, and asks for `divide` in the same way. Both count for the one limit on steps and the one on nested calls.

Symbols and ids of structs have the id of their module in them, so those of two modules are never the same. `Core_eval.bodies` is the table of the file that is checked, and it knows the structs of all that the file reaches.

The alternatives were to lower each function when its module is read, which costs time for the functions that no constant calls, and to lower it with the types of the file that calls it, which would do so again for each such file.

An error in the body of `ratio` is reported in `table.clm`. Then no call in `main.clm` runs, and nothing is said about it, as for an error in a type there.

**An error is in the file that is checked.** A diagnostic is about one file, and so are all its spans. So an evaluation that stops in another file is reported at the last place that is in this one, and a note says where it stopped. The path of the file in it starts from the directory of the file that is checked, so it does not depend on where the compiler runs:

```
error: evaluation of the initializer of a module-level variable failed
    ┌─ main.clm:4:12
  4 │  int none = table::ratio(0);     // error, below
    │             ^^^^^^^^^^^^^^^ the call of `ratio` stops
    = note: in `divide`, at low.clm:1:45: this divides by zero
```

The last place here can also be a statement of a `constexpr` function of `main.clm` that called `ratio`, or that a function of another file called through a pointer (`stopped` in `constexpr_functions.ml`).

**The file knows more about its own types than the others do**, if it has a `.clmi`:

```c
// main.clmi
type Key;
```
```c
// table.clm
module main = #include "main";

constexpr bool is_none(main::Key*? key) { return key == nullptr; }
```
```c
// main.clm
module table = #include "table";

type Key = struct { int number; };

constexpr bool has_none() {
    Key key = { 1 };
    return table::is_none(&key); // a `Key*`, and in `table` a pointer to an abstract type
}

int[has_none() ? 1 : 2] two = {};
```

The evaluator compares types, and would say that `is_none` reads a pointer as one of another type. So `as_seen_here` puts the struct for `main::Key` in the Core of `is_none`, for this file only. That is the substitution that `Interface` itself uses to compare a `.clm` with its `.clmi` (`declarations.real`).

### What a `.clmi` defines is checked there, and is in the C of its `.clm`

```c
// table.clmi
type Key;

constexpr bool is_none(Key*? key) { return key == nullptr; }
```
```c
// table.clm
type Key = struct { int[is_none(nullptr) ? 2 : 1] cells; };

bool has_one(Key* key) { return !is_none(key); }
```

1. The `.clmi` is read as an interface, and `is_none` is checked then, as any `constexpr` function of a file. In it `Key` is an abstract type. Its errors are those of `table.clmi`, and are reported once however many files include it.
2. For the `.clm`, `is_none` is a function of another file. `is_of_file` in `constexpr_functions.ml` tells it from those that the `.clm` defines. A constant gets it from `of_modules`, with the id of the module itself, and `as_seen_here` puts the struct for `Key` in it, as above.
3. Nobody compiles a `.clmi` by itself, so the C of `table.clm` defines `is_none` ([lower.md](lower.md), "What the interface defines is lowered with it").

An operation in it that is certain to fail is reported in step 1, as no later step looks at the body (`always_fails`).

The two files are of one module, so an id that had only the module and a number could be that of two things. A local and a struct of a function have the file in their id (`Symbol.Body_id.origin`), so the `S` of a function in the `.clmi` is never that of one in the `.clm`, also if both start at the same offset.

The alternative was to check the body again in the `.clm`, with its types. That would report each error twice, and could accept a body there that the `.clmi` rejects.

### A check that is certain to fail is an error

```c
int f(int x) {
    int c = (1 / 0) + 1;
    x /= 0;
    return x + c;
}
```

```
error: this operation will fail at run time
    ┌─ main.clm:2:16
  2 │      int c = (1 / 0) + 1;
    │                 ^ this divides by zero
error: this operation will fail at run time
    ┌─ main.clm:3:7
  3 │      x /= 0;
    │        ^^ this divides by zero
```

`Failures.in_function` looks for these in the `Typed.t` of a whole function. It reports the innermost operation that fails, so not the `+`. It asks `Constant.undefined_with` where only one operand is constant, as in `x /= 0`.

### What is stored in a bit-field is checked

```c
type Flags = struct { unsigned int level : 3; int whole : 32; };
void f(Flags* flags, int n) {
    flags.level = n;
    flags.whole = n;
}
```

The value for `level` becomes an `In_range` of 0 to 7 (`Expression.expr_for_member`). The one for `whole` does not, as that bit-field has every value of its type. For `+=`, `++` and the like, `Lower` checks the result by the `range` of the member.

The `In_range` is inside the conversion that is not written, `Convert (In_range n)`. So an integer is checked as it is, and not what is left of it as the type of the member (`require_in_range`). A cast is part of the value, and comes before the check.

## Check: initializers

### Braces keep the order in which they are written

```c
type Point = struct { int x; int y; };
type Line = struct { Point from; Point to; };
int one() { return 1; }
int two() { return 2; }
Line f(Line a) {
    Line b = { .to.x = one(), two(), .from = a.to };
    return b;
}
```

The initializer becomes a `Members`: the values in the order written, and a `layout` that says where each goes.

```
 values    0: one()    1: two()    2: a.to

 layout    Line
             |-- from    value 2
             +-- to
                  |-- x  value 0
                  +-- y  value 1
```

They are kept apart since the order written is the order in which they are evaluated.

`filled` goes through the items. Each value is for a path, as `.a[1] = x` goes through several parts, and a member can be in an anonymous one:

| Item | Is for | Has a value then | What comes next |
|---|---|---|---|
| `.to.x = one()` | `to.x` | `to.x` | `to.y` |
| `two()` | `to.y` | `to` | nothing |
| `.from = a.to` | `from` | `from`, `to` | `to` |

- `add` puts a value in a tree of what has a value so far (`given`). There a second value for a part is found, or a second member of a union.
- A value with no designator is for the first of `rest`, a lazy sequence of what comes after the last path (`positions_after`).
- At the end, what is not in the tree is reported (`missing_in`), with the elements of an array as ranges.
- Where an item was reported, which part comes next is not known, and nothing is said to be missing.

```c
int[10] d = { [0] = 1, [4] = 2 };
```

```
error: missing elements in initializer of `int[10]`
    ┌─ main.clm:1:13
  1 │  int[10] d = { [0] = 1, [4] = 2 };
    │              ^^^^^^^^^^^^^^^^^^^^ missing `[1]` to `[3]` and `[5]` to `[9]`
    = help: use `{}` to make every element zero
```

`{}` for an array, a struct or a union that has a zero (`Value_facts.has_zero`) becomes `Zeroes`.

### Braces for a slice make an array

```c
int first(int n) {
    int[] xs = { [2] = 30, [0] = n, 20 };
    return xs[0];
}
```

This becomes a `Slice_literal`. It is checked as an array with no limit, whose length is then the largest index and one. Here that is 3.

The length of a `T[*]` is found in the same way, but earlier, when the type is read (`count` in `elaborate.ml`). So a designator there is a constant in a type, and can name only constants, as the length of an array can. Counting has no types of members, so a value with no designator after a nested one, such as `[0].x = 1`, is not counted. That is reported as not implemented.

### Braces take their type from what is around them

The type that is required of a `?:` is required of each branch, so that a branch can be a braced initializer. If it is a type of numbers, the branches first convert to one type, as in C.

```c
type Point = struct { int x; int y; };
Point f(bool b, Point q) {
    Point p = b ? { 1, 2 } : q;
    double d = b ? 1 : 2.5;
    return p;
}
```

That holds inside other braces too. `member_value` requires the type of a member or an element of a value that is or can be braces (`can_be_braced`).

Any other value for a struct or an array has its type inferred first, to find where inner braces were left out. C allows `Line r = { 1, 2, 3, 4 };`, and here it is not implemented.

### An enum union gives one case

An enum union is a `Ty.body` beside those of the structs, with its cases as members, where `Void` is a case with no payload. A value of one is a `Case_of`.

## Check: control flow

### Which facts hold at each point

`Flow` holds what is known at the point that the check has reached:

- whether control can get there
- which variables may have no value yet
- which optionals were found not to be null

`Statement` moves it along the paths of the function. Where paths meet, only what holds on all of them is still known:

```c
int pick(bool b) {
    int x;
    if (b) {
        x = 1;
    }
    return x;
}
```

```
           int x;              x may have no value
             |
           if (b)              branch
           /    \
      x = 1;     |             x has a value on the left only
           \    /
         return x;             x may have no value: an error
```

`goto` and `arrive` join what is known where jumps meet, as after a `break`. `branch` does it for the two sides of an `if` or a `?:`. `Expression.condition` gives what is known where a condition holds and where it fails.

`Check.check_end` reports a body whose end can be reached in a function that must return a value, `main` included.

### An optional that is not null is read as a `T*`

This is what makes `node.value` right in the program at the start. It is only for a local variable or a parameter. Nothing is found out about these:

| | Why |
|---|---|
| a variable whose address is taken anywhere in the module (`addressed` of `State.t`) | it can change where no assignment to it is written |
| a member, or what a pointer points to | the same |
| a variable of the module | any function can assign to it |
| one that is `volatile` | each read can differ |

At the start of a loop, everything that the loop assigns to anywhere is forgotten (`Uses.assigned`). So one pass over the body is enough:

```c
int take(int n) { return n; }
int h(int*? p, int*? q) {
    if (p == nullptr) {
        return 0;
    }
    loop {
        take(*p);
        p = q;
    }
}
```

```
error: cannot dereference a pointer that may be null
    ┌─ main.clm:7:14
  7 │          take(*p);
    │               ^^ `int*?` may be null
    = help: check it first, as in `if (p)`, or use `p!` if it is never null
```

### Every jump says what it leaves

`Statement` gives each loop and `switch` a `Typed.label`, and finds the one that each `break` and `continue` means. No later phase has to look for it.

## Check: `switch`

### Every case of an enum is covered

`Cases` checks the labels. A `switch` on an enum or an enum union has a case for each enumerator or case, or a `default`:

```c
type Color = enum { Red, Crimson = 0, Green };
void f(Color c) {
    switch (c) {
        case Crimson:
            break;
    }
}
```

```
error: non-exhaustive `switch`: `Green` not covered
    ┌─ main.clm:3:12
  3 │      switch (c) {
    │             ^^^ `Green` not covered
    = note: the operand has type `Color`
    = help: add the missing cases, or a `default` for all of the others
```

With no `default` its `otherwise` is `Impossible`: control does not go past the `switch` for want of a case, and `Lower` makes such a value a failed check.

### A label of an enum union can bind a variable

```c
type Shape = enum union { float circle; float square; void none; };
float area(Shape s) {
    switch (s) {
        case .circle(r):
            return 3.0f * r * r;
        case .square( *side ):
            *side += 1.0f;
            return *side * *side;
        case .none:
            return 0.0f;
    }
}
```

A label becomes a `Case`, and what it binds the `bound` of its clause: a variable that `Lower` declares at the start of the body. Here `r` is a copy, and `side` is a pointer into `s`.

### Falling through has to be meant

The end of a clause's body leads to the next clause, so `Typed` has nothing for `[[fallthrough]];`. It only turns a warning off:

```c
void f(int n) {
    switch (n) {
        case 0:
            n = 1;
        case 1:
            n = 2;
            [[fallthrough]];
        default:
            n = 3;
    }
}
```

```
warning: implicit fallthrough into a `switch` case
    ┌─ main.clm:5:9
  5 │          case 1:
    │          ^^^^^^^ reached from the previous case
    = help: end the previous case with `break;`, or with `[[fallthrough]];` if this is intended
```

- `Flow` remembers whether every path to a point has met one (`mark_fallthrough`). The warning is for the end of a body that can be reached and is not marked.
- `next` in the context says whether a case comes right after a statement. Anywhere else `[[fallthrough]];` is an error.

## Check: `defer`

### A deferred statement is put at each exit

The rest of the compiler does not know `defer`:

```c
void close_it(int file) {}

int work(int file, int n) {
    defer close_it(file);
    while (n > 0) {
        defer n -= 1;
        if (n == 5) {
            return n;
        }
    }
    return 0;
}
```

```
 exit                             what runs there
 return n;                        n -= 1;  then close_it(file);
 the end of the loop's body       n -= 1;
 return 0;                        close_it(file);
```

`Statement.defer` makes a `Deferred.t`, which is in the context for the rest of its block. The exits are `break`, `continue`, `return` and the end of the block. Each checks the deferred statements that it runs again, from the syntax, with what `Flow` knows there, and puts the result before the jump.

- For a `return` they are in the `Return`, as they run after its value is known. So `return n;` gives 5 above.
- Nothing is copied to an exit that control cannot reach.
- A statement is checked as many times as its block has exits, and one in a nested `defer` as many times as the product of them. Real code has few of both.

Inside a deferred statement, the context has only the loops and what is deferred inside it. `within` keeps the loops outside, to tell a jump out of the statement from one that has nothing to leave.

### What is wrong at several exits is reported once

What is known differs from exit to exit, so a statement can be right at one and wrong at another:

```c
int f(bool early) {
    int x;
    defer x += 1;
    if (early) {
        return 0;
    }
    x = 1;
    return x;
}
```

```
error: used variable `x` is possibly uninitialized
    ┌─ main.clm:3:11
  3 │      defer x += 1;
    │            ^ `x` used here but it is possibly uninitialized
  4 │      if (early) {
  5 │          return 0;
    │          --------- the deferred statement runs here
```

What is found at each exit is collected (`Diagnostics.collecting`), and `Deferred.report` reports it at the end of the block:

| Found | Reported |
|---|---|
| an error at every exit, and also if the statement ran where the `defer` is | once, as it is |
| any other error | once, and it also points at the exit |
| a warning at every exit | once |
| a warning at some exits | not at all, as code that is unnecessary at one can be needed at another |

A statement that never runs is checked once, at the `defer`.

## Where to look

For `Interface`:

1. `lib/ty/ty.mli`: the types, and where a `const` is kept.
2. `lib/interface/interface_intf.ml`: what the phase gives. `interface.mli` only includes it.
3. `lib/interface/elaborate.mli`: from a written type to a `Ty.t`. Then `lib/interface/body_progress.mli` for the order in which the members of structs are read.
4. `read` in `lib/interface/interface.ml`: the order of the steps, with the reason for it.
5. `found` in `lib/interface/interface.ml`: what a name is, found on demand for a constant or for a `constexpr` function. Then `lib/interface/constant_progress.mli` for the `constexpr` constants, `declaration_progress.mli` for the functions and the variables, and `enumerators` in `elaborate.ml` for the values of one body.
6. `lib/interface/matching.ml`: whether a module is what its module type says, with `mismatch.mli` for the errors.
7. `lib/externs/externs.mli`: whether the `extern` declarations of several modules agree.
8. `lib/interface/function_declarations.mli`: what the declarations of one function must say the same, which `add_symbol` in `interface.ml` and `match_function` in `matching.ml` ask. `lib/interface/qualifiers_without_effect.mli` has the warnings for what they say in vain.

For `Check`:

1. `lib/typed/typed.ml`: the tree that comes out.
2. `lib/check/check.mli`: the parts of the phase.
3. `lib/check/expression.mli`: conversions, places and conditions.
4. `lib/check/flow.mli`: what is known at each point, with drawings.
5. `lib/check/deferred.mli`, `cases.mli`, `constant.mli`, `constant_expression.mli` and `failures.mli`, each with a program.
6. `lib/check/constexpr_functions.mli`: a call of a `constexpr` function where a constant is needed, with `check` and `runnable` in its `.ml` for the steps. `lib/check/lowered_functions.mli` has those of other modules. Then `lib/check/constexpr_body.mli` for what a body must not do, and `lib/check/evaluated.mli` for the values that go into the evaluator and come out.
7. `lib/check/errors.mli`: every message, with a program that gives it.
