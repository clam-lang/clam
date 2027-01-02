# C backend and driver

The backend takes the Core of one module, as [Mono](mono.md) leaves it, and writes one file of C. The driver is what surrounds it, and all the other phases: it reads the files, runs the phases in order and collects what they report.

```
    Core.t                C_backend.emit                C23, as text
    a statement for  ----------------------------->     a line for each
    each step                    |                      statement
                                 v
                          Source_map: which part of the module
                          each line of the C was made from
```

The C is for a debug build, in which a failed check stops the program. The two release modes of [DESIGN.md](../../DESIGN.md) are not implemented.

# C backend

## A program on its way through

[lower.md](lower.md) follows this function to its Core, and `Mono` has nothing to change in it:

```c
int first_over(int[] xs, int limit) {
    for (size_t i = 0; i < xs.len; i++) {
        if (xs[i] > limit) {
            return xs[i] - limit;
        }
    }
    return 0;
}
```

```
int first_over(int[] xs, int limit) {
  {
    unsigned long i;
    i = 0;
    l3: loop {
      bool %5 = i < xs.len;
      if (%5) {} else { break l3; }
      unsigned long %7 = #check_index(i, xs.len);
      bool %8 = xs.ptr[%7] > limit;
      if (%8) {
        unsigned long %9 = #check_index(i, xs.len);
        int %10 = xs.ptr[%9] - limit;
        return %10;
      }
      i = i + 1;
    }
  }
  return 0;
}
```

Below is its C, as `clamc` prints it. The start of the file and what is declared before the function are left out.

```c
int clam_first_8b04d5e3_first_over(struct clam_slice_int clam_0_xs, int clam_1_limit)
{
    {
        unsigned long clam_2_i;
        clam_2_i = 0UL;
        while (true)
        {
            bool clam_5_tmp = (clam_2_i < clam_0_xs.clam_1);
            if (clam_5_tmp)
            {
            }
            else
            {
                goto clam_end_3;
            }
            unsigned long clam_7_tmp = clam_index_unsigned(clam_2_i, clam_0_xs.clam_1, clam_file, 3, 15);
            bool clam_8_tmp = (clam_0_xs.clam_0[clam_7_tmp] > clam_1_limit);
            if (clam_8_tmp)
            {
                unsigned long clam_9_tmp = clam_index_unsigned(clam_2_i, clam_0_xs.clam_1, clam_file, 4, 22);
                int clam_10_tmp = clam_sub_int(clam_0_xs.clam_0[clam_9_tmp], clam_1_limit, clam_file, 4, 26);
                return clam_10_tmp;
            }
            clam_2_i = clam_add_ulong(clam_2_i, 1UL, clam_file, 2, 37);
        }
        clam_end_3:;
    }
    return 0;
}
```

Go through the two side by side. Nearly every statement of Core is one line:

| Core | C | Why |
|---|---|---|
| `i`, `%7` | `clam_2_i`, `clam_7_tmp` | a local has its number and its name |
| `xs.ptr`, `xs.len` | `clam_0_xs.clam_0`, `clam_0_xs.clam_1` | a member is known by its index |
| `#check_index(i, xs.len)` | a call of `clam_index_unsigned` | a check is a function, which gets the line and the column too: 3 and 15 |
| `- limit` | a call of `clam_sub_int` | an `int` can overflow, so this is checked too, at 4 and 26 |
| `l3: loop` | `while (true)` and `clam_end_3:` | a `break` becomes a `goto` to a label after what it leaves |

## The parts of a file

C reads a file from top to bottom, which gives the order:

```
    1  the start         generated, from what, #include "clam.h"
    2  C headers         the program's own, if there are any
    3  types, declared   struct clam_m_Path;
    4  types, defined    the same, with their members
    5  names, declared   extern int clam_m_limit;
    6  variables
    7  functions
    8  C's main          only for the module that the program starts at
```

[c_backend.mli](../../lib/c_backend/c_backend.mli) shows each part for a small module.

- The first lines say that the file is generated, and from what. They turn `clang-format` off.
- C's `main` calls that of the module, with a slice of `argv` if it takes one.
- A module that is made from another one, as by `module s : Shape = shape;`, has nothing in the C. `Mono` has put `shape::sum` where the Core had `s::sum`.

## Every name is made from the module's path

```c
extern int abs(int n);
type Pair = struct { int a; int b; };
int limit = 3;
int[2] f(Pair p, const char[] name) {
    int count = abs(p.a);
    return { count, limit };
}
```

in `names.clm` gives these names:

| Clam | C |
|---|---|
| `limit`, of the module | `clam_names_a8998c31_limit` |
| `abs`, declared `extern` | `clam_extern_abs` |
| `Pair` | `struct clam_names_a8998c31_Pair` |
| `a`, the first member of `Pair` | `clam_0` |
| `int[2]` | `struct clam_array2_int` |
| `const char[]` | `struct clam_slice_const_char` |
| `count` | `clam_2_count` |

- `a8998c31` is a hash of the path of the module's file, without its extension. It tells apart two modules whose files have one name. The path is from the root of the project, which `clam` gives to each `clamc` with `--project-root`. So a name is the same in every checkout, whichever directory the build is started in. All modules of a program have to be compiled with one root, or the names of one are not those that another uses.
- The rest of the C is the same in every checkout too, but for the `#include` of a C header that is given by a relative path. It has the absolute path, as the C is in another directory than the module.
- What the program declares `extern` is linked to its symbol by an `__asm__` label: `extern int clam_extern_abs(int) CLAM_SYMBOL("abs");`. It can't have the name `abs` in the C, as a header in the same file can declare that too.

### What is in a module of the file has the path to it in its name

```c
// main.clm
type Cell = struct { int n; };

module m {
    type Cell = struct { long n; };
    int count = 0;
}
```

| Clam | C |
|---|---|
| `Cell` | `struct clam_main_fad58de7_Cell` |
| `m::Cell` | `struct clam_main_fad58de7_1m_Cell` |
| `m::count` | `clam_main_fad58de7_1m_count` |

`1m` is the module `m`, whose name has one character. No name in Clam starts with a digit, so no name of the file can be the same as one of `m`. The length tells `a::b_c` from `a_b::c`.

### What a functor makes has a longer name

```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::cell(int_ord);
```

`cell` is the functor of [mono.md](mono.md), with a struct, a variable and a function:

| Clam | C |
|---|---|
| `a::checks` | `clam_main_fad58de7_1a_checks` |
| `a::holds` | `clam_main_fad58de7_1a_holds` |
| `a::Cell` | `struct clam_coll_36d72e22_4cell_16980910_Cell` |

- `1a` is the module `a`, as above.
- The struct is that of `cell(int_ord)`, whichever module applies it. So its name has the module and the name of the functor, and `16980910` is a hash of the arguments.
- A functor in a module has the names of both, as in `5small4cell`. So the types of `small::cell(int_ord)` and `big::cell(int_ord)` have different names.
- No name depends on a line or an offset, so `main.c` stays as it is if `coll.clm` gets a new line.

### Two structs with one name have a number

A function can declare a struct, so a module can have several with one name:

```c
int first() {
    type Pair = struct { int a; int b; };
    Pair p = { 1, 2 };
    return p.a;
}
long second() {
    type Pair = struct { long a; long b; };
    Pair[2] p = { { 1, 2 }, { 3, 4 } };
    return p[1].a;
}
```

The first is `clam_tagnames_f73ef7e2_Pair` and the second `clam_tagnames_f73ef7e2_2_Pair`. One with no name has only a number.

- `Lower` counts them (`Struct_numbers`), while it still knows every struct of each interface. `Mono` then leaves out those that the module does not use. So every module gives a struct the same tag.
- With `module store : Store { ... }` in the body of a functor, the body knows a struct of `Store` twice: in `store`, and as whoever uses `store` sees it. Both are one struct in an application, with the number of the one that it really is (`own_adts` in `Mono`'s `Instance`).
- Those of the interface are counted first, and those in functions last, as only the module itself sees them.
- A struct of a C header has the name that the header gives it, and no other ([below](#a-struct-of-a-header-is-the-headers)).
- The offset of a body is not in its tag. A comment in an interface would then change the C of other modules.
- `Tags` keeps for each struct what kind it is, beside its name.

## An array is a struct, and so is a slice

C can't assign, pass or return an array. In a struct it can, so each array type gets one. A slice is a struct of a pointer and a length.

```c
type Point = struct { int x; int y; };
type Path = struct { Point[2] ends; Path*? next; const Point[] marks; };
type Shape = enum union { int side; Point corner; void none; };
Point first(Path p, Shape s) {
    return p.ends[0];
}
```

The types of this module are, with the hash left out of each name:

```c
struct clam_types_Point { int clam_0; int clam_1; };
struct clam_array2_struct_types_Point { struct clam_types_Point clam_0[2]; };
struct clam_slice_const_struct_types_Point {
    const struct clam_types_Point* clam_0; unsigned long clam_1; };
struct clam_types_Path {
    struct clam_array2_struct_types_Point clam_0;
    struct clam_types_Path* clam_1;
    struct clam_slice_const_struct_types_Point clam_2; };
struct clam_types_Shape {
    int clam_tag;
    union { int clam_0; struct clam_types_Point clam_1; struct clam_void clam_2; }; };
```

- The tag of an array or a slice is made from the type of its elements. For a struct, a union or an enum union, the kind is in it too, as in `array2_struct_types_Point`.
- An array that differs from another only in the `restrict` of its elements is the same struct in C.
- A struct and a union are what they are in C. An enum union is a struct of its tag and an unnamed union of the payloads.

### A pointer to an array points to an array of C's

```c
int[2][3] table = { { 1, 2, 3 }, { 4, 5, 6 } };

int[3]* row(size_t i) {
    return &table[i];
}

int first(int[3]* at) {
    int[3] copy = *at;
    *at = {};
    return copy[0];
}
```

```c
struct clam_array3_int { int clam_0[3]; };
struct clam_array2_array3_int { int clam_0[2][3]; };

int (*clam_arr_47c80780_row(unsigned long clam_0_i))[3]
{
    unsigned long clam_1_tmp = clam_index_unsigned(clam_0_i, 2UL, clam_file, 4, 18);
    int (*clam_2_tmp)[3] = (&clam_arr_47c80780_table.clam_0[clam_1_tmp]);
    return clam_2_tmp;
}

int clam_arr_47c80780_first(int (*clam_3_at)[3])
{
    struct clam_array3_int clam_4_copy;
    __builtin_memmove((&clam_4_copy), (&(*clam_3_at)), sizeof(int [3]));
    __builtin_memmove((&(*clam_3_at)), (&(struct clam_array3_int){}), sizeof(int [3]));
    unsigned long clam_5_tmp = clam_index_signed(0, 3UL, clam_file, 10, 16);
    return clam_4_copy.clam_0[clam_5_tmp];
}
```

- `int[3]*` is `int (*)[3]`, the type that C has for it. A pointer to our struct would be another type, and a function of C that takes the first can't be called as one that takes the second.
- So a place has a `form`. `As_value` is a struct, which C can assign. `C_array` is an array of C's: what is behind a pointer, an element of another array, and a variable of C.
- One `C_array` is copied by its bytes. If it is read in the middle of an expression, it is copied to a new struct first (`as_value`).
- The bytes of a `volatile` one can't be copied, so its elements are read or written one after another (`write_elements`). So are those of an array whose structs have a `volatile` member, and the arrays in the value of such a struct (`Tags.has_volatile_member`).
- C can't put an array that is in a variable into the braces of another. That one is left out of the braces and copied to its place afterwards (`copied_parts`).
- C needs the size of the elements for `struct Point (*)[3]`, so `Aggregates` has the definition of `Point` for it. That is why a struct can't have a pointer to an array of itself ([check.md](check.md)).

### What has another alignment than its type has a typedef

```c
// own.h
struct desc { unsigned long addr; unsigned int len; };
typedef struct desc desc_t __attribute__((aligned(16)));
typedef struct desc packed_desc __attribute__((aligned(1)));
typedef unsigned int packed_uint __attribute__((aligned(1)));
void publish(desc_t *first);
```

```c
// main.clm
module own = #include "own.h";

void send(own::desc_t desc) {
    own::publish(&desc);
}

unsigned int length(const own::packed_desc* at) {
    const own::packed_uint* len = &at.len;
    return *len;
}
```

C can say how the target of a pointer is aligned only with a typedef. The one of the header can't be used, as Core has only the type and the number. So the C has its own, one for each pair (`Aggregates.Aligned`), here without the module names in it:

```c
typedef struct desc clam_aligned16_struct_desc __attribute__((aligned(16)));
typedef struct desc clam_aligned1_struct_desc __attribute__((aligned(1)));
typedef unsigned int clam_aligned1_uint __attribute__((aligned(1)));
static_assert(alignof(clam_aligned16_struct_desc) == 16);

void clam_main_send(struct desc clam_0_desc_given)
{
    clam_aligned16_struct_desc clam_0_desc = clam_0_desc_given;
    clam_aligned16_struct_desc* clam_1_tmp = ((clam_aligned16_struct_desc*)(&clam_0_desc));
    (publish)(clam_1_tmp);
}

unsigned int clam_main_length(const clam_aligned1_struct_desc* clam_2_at)
{
    const clam_aligned1_uint* clam_3_len;
    clam_3_len = ((const clam_aligned1_uint*)(((const unsigned char*)(&(*clam_2_at))) + __builtin_offsetof(struct desc, len)));
    return (*clam_3_len);
}
```

- The typedef comes after the whole type: GCC ignores the attribute if the struct is only declared.
- A parameter of C has the alignment of its type, whatever typedef it is written with. So one that needs more is copied to a variable.
- `&at->len` has the type `unsigned int*`, and is undefined where the address is not a multiple of 4. So the address is worked out in bytes (`part_of`). `at->len` itself can be read and written, as both compilers see where it is.
- To index a `clam_aligned16_struct_desc*`, it is first cast to a `struct desc*`. C takes all that it points to for aligned to 16, and the second one may not be.
- `Aggregates` finds the types that need one, as it finds the structs. That includes a type that only a cast or an assertion of the C has: for `void* p = &h::table[2];`, the C has the type of `&h::table` in an assertion.
- An array has two typedefs, one for the array of C's and one for our struct.

### A type comes after what it has in it by value

C has to know the size of a part before it can lay out the whole. So `Point` is first, then `Point[2]`, then `Path`. A pointer or a slice needs only the name of what it points to, which is why all types are declared before any is defined.

`Aggregates.in_definition_order` finds every struct, array and slice type that the module uses, and puts them in that order. What comes from a C header is not among the imports, so its types are found where they are used. A struct of a header has its definition there, and needs none here.

### C decides the size and the alignment

Core has neither. All that it has to say about layout is `Align_of`, which becomes an `alignof`. But [Core_layout](../../lib/core_layout/core_layout.mli) works out each size, to find a type that is too large. The C checks that its compiler agrees.

### The C checks what is taken for granted about its compiler

```c
// own.h
#pragma once

struct flags { unsigned int ready : 1; int count; };
extern int level;
static inline int next(int n) { return n + 1; }
```
```c
// main.clm
module own = #include "own.h";

type Bits = struct { int a : 3; int b : 3; };

int read(struct own::flags flags, Bits bits, int[] xs) {
    return flags.count + bits.a + xs[0] + own::level;
}

int(int)* step() {
    return own::next;
}
```

```c
CLAM_CHECK_LAYOUT(struct flags, 8, 4);
CLAM_CHECK_OFFSET(struct flags, count, 4);
CLAM_CHECK_TYPE(&(*(struct flags*)0).count, int*);
CLAM_CHECK_LAYOUT_AT_MOST(struct clam_main_fad58de7_Bits, 8, 4);
CLAM_CHECK_LAYOUT(struct clam_slice_int, 16, 8);
CLAM_CHECK_FUNCTION((next), int, (int));
CLAM_CHECK_TYPE(&(level), int*);
```

These are macros in `clam.h`, each a `static_assert` whose message names the type. They are in one block after the types (`write_assertions`). `clang` can be another version than the one that reads the headers, or have an option such as `-fshort-enums`.

| What is taken for granted | Where it is checked |
| --- | --- |
| the size and alignment of a struct, a union, an enum union or a slice | `CLAM_CHECK_LAYOUT` |
| at most this size, for one with a bit-field: C puts several into one unit, and `Core_layout` counts each as a whole one | `CLAM_CHECK_LAYOUT_AT_MOST` |
| an array of C's and the struct around ours have one layout, as one is copied to the other | `CLAM_CHECK_SAME_LAYOUT` |
| where a header has a member, and with which type | `CLAM_CHECK_OFFSET`, `CLAM_CHECK_TYPE` |
| the type of a header's variable or macro, and the integer type of an `enum` | `CLAM_CHECK_TYPE` |
| the type of a header's function whose address is taken | `CLAM_CHECK_FUNCTION` |
| the size of each number, of `bool`, of a pointer and of `clam_void` | once, in `runtime.c` (`pp_target`) |
| a pointer with `restrict` and one without, a string literal and the integers in it | once, in `runtime.c` (`assertions_for_casts`) |

- **A call of a header's function needs no check.** No argument and no result has a cast, so the C compiler compares the types itself. An assertion would also reject what is right: in GCC, glibc's `strtof32` gives a `_Float32`, which is not the type `float` and converts to it.
- **A pointer to a `_Float32` is cast at the call.** To clang, which reads the headers, `_Float32` is another name for `float`, and to GCC it is a type of its own. So `modff32(2.75f, &whole)` becomes `(modff32)(0x1.6p+1f, (typeof(_Float32)*)clam_2_tmp)`. Only such an argument has a cast (`lib/c_headers/extended_floats.mli`). A pointer to `modff32` itself is an error of Clam, as no type is right for both.
- **GCC has another type for a function that is declared `indirect_return`**, as glibc's `swapcontext` is on arm64. `CLAM_CHECK_FUNCTION` takes that one too.
- **A cast that the program writes has none.** `(char*)p` differs on purpose.
- **A constant of a header has none.** Only its value is in Core, and the C often does not include that header.
- What is checked of a header is written as a line of a header, so that a deprecated function is not warned of twice.

## A checked operation is a function in `clam.h`

What C leaves undefined for some values is not left to it. There is one function for each operator and integer type, such as `clam_add_int`:

```
    the module's C      clam_index_unsigned(clam_2_i, len, clam_file, 3, 15)
                                    |
    clam.h                is the index less than the length?
                                    | no
    runtime.c           clam_fail(clam_file, 3, 15, "index out of bounds")
                                    |
    the user sees       first.clm:3:15: check failed: index out of bounds
```

- `clam.h` (`Prelude.header`) is included by every file. `clam_fail` is in a file of its own, `runtime.c` (`Prelude.runtime`).
- `clam_file` is a variable of the C with the name of the `.clm` that the function is from. It is given to each check, and is not one variable that `clam.h` reads, as the functions of a C file can be from several `.clm` files. The second of those is `clam_file_2` (`File_names`).
- An index calls `clam_index_signed` or `clam_index_unsigned`. A bound of a slice calls one of `clam_slice_end_signed`, `clam_slice_start_signed` and the two for unsigned.

### Which operators are functions

```c
unsigned f(unsigned a, unsigned b) {
    return (a + b) ^ (a >> 3);
}
```

```c
unsigned int clam_wrap_ccfc59a5_f(unsigned int clam_0_a, unsigned int clam_1_b)
{
    unsigned int clam_2_tmp = clam_add_uint(clam_0_a, clam_1_b, clam_file, 2, 15);
    unsigned int clam_3_tmp = clam_shr_uint(clam_0_a, ((unsigned long long)3), clam_file, 2, 25);
    unsigned int clam_4_tmp = (clam_2_tmp ^ clam_3_tmp);
    return clam_4_tmp;
}
```

- All arithmetic on integers is, except `&`, `|` and `^`, which C always defines.
- An unsigned operation wraps, so `clam_add_uint` checks nothing.
- `Check` has promoted the operands, so there is no function for a type narrower than `int`.
- The count of a shift can have a type of its own, and is passed as an `unsigned long long`.
- Arithmetic on floating types is C's own operators.

### A floating number is checked before it becomes an integer

```c
long f(double x, float y) {
    return (long)x + (int)y;
}
```

In the C, `(int)y` is

```c
    int clam_3_tmp = ((int)clam_to_integer_signed(clam_1_y, (-0x1.00000002p+31), (0x1p+31), clam_file, 2, 22));
```

The value must be between the two numbers. They are the nearest ones on each side that do not fit: -2147483649 and 2147483648. The largest `long` is not a `double`, so a comparison with what still fits would not work. For a `long double` the two are `long double`s. `Floating.truncatable` gives them.

## An expression of C is a tree

Types and expressions become a `C_ast`, which `C_print` writes.

- An operator or a cast is always in parentheses: `bool clam_5_tmp = (clam_2_i < clam_0_xs.clam_1);`. So an expression means the same wherever it is put, and nothing that makes one has to think of precedence.
- What can be in braces is an `init` and not an `expr`, as in C.
- C that names something of a header is only in `Header_name` and `Header_type`.

Statements and declarations have no tree. `C_backend` writes them line by line with a `Writer`, which indents them. Each brace of a statement has a line of its own.

## Control flow is flat

A `break` of Core names what it leaves, and C can only leave the innermost loop. So it becomes a `goto` to a label after the block. This is the `switch` that [lower.md](lower.md) shows as Core with three blocks inside one another:

```c
int weight(int n) {
    int total = 0;
    switch (n) {
        case 0:
            total = 1;
            [[fallthrough]];
        case 1:
            total += 2;
            break;
        default:
            total = 9;
    }
    return total;
}
```

```c
int clam_sw_43b36d42_weight(int clam_0_n)
{
    int clam_1_total;
    clam_1_total = 0;
    switch (clam_0_n)
    {
        case 0: goto clam_end_3;
        case 1: goto clam_end_4;
        default: goto clam_end_5;
    }
    clam_end_3:;
    clam_1_total = 1;
    clam_end_4:;
    clam_1_total = clam_add_int(clam_1_total, 2, clam_file, 8, 19);
    goto clam_end_2;
    clam_end_5:;
    clam_1_total = 9;
    clam_end_2:;
    return clam_1_total;
}
```

A named block has no braces in the C: it is its statements and then its label. With braces, each case would be nested in the one after it, and clang takes no more than 2048 brackets inside one another. So a `switch` can have thousands of cases. A chain of `else if` is flat in Core already.

A label that nothing jumps to is left out (`Jumped_to`), as after a `switch` whose cases all return. At the end of a function, GCC would take it for a way to the end: with `-O0 -fsanitize=address` it then warns `control reaches end of non-void function`.

## A function has its exact type everywhere

```c
extern int putchar(int c);

int twice(int(int)* f, int n) {
    return f(f(n));
}

int g(int n) {
    return twice(&putchar, n);
}
```

```c
int clam_fp_0666f0ac_twice(int (*clam_0_f)(int), int clam_1_n)
{
    int (*clam_3_tmp)(int) = clam_0_f;
    int clam_2_tmp = clam_0_f(clam_1_n);
    int clam_4_tmp = clam_3_tmp(clam_2_tmp);
    return clam_4_tmp;
}
```

- C calls a function through the type that it is defined with, or the call is undefined (6.5.3.3). So a pointer to one has its whole type, also in a struct, in an array and in the type of another function. Then a function of C can call one of Clam, and the other way round.
- `C_print.pp_declaration` writes the name into the middle of the type: `int (*clam_0_f)(int)`.
- The tag of an array or a slice of them has the whole type in it, as `clam_array2_function1_int_int`.
- A cast from one type of function to another that C does not find compatible goes through `clam_function`, as compilers warn of one that does not. Nothing is ever called as a `clam_function`.

### An `enum` of a header is an integer in the type of a function

```c
// color.h
enum color { RED, GREEN };
static inline enum color twice(enum color (*step)(enum color), enum color c) {
    return step(step(c));
}
```
```c
// main.clm
module h = #include "color.h";

enum h::color other(enum h::color c) {
    return c == h::RED ? h::GREEN : h::RED;
}

int main() {
    return (int)h::twice(other, h::RED); // the header calls `other`
}
```

```c
unsigned int clam_main_fad58de7_other(unsigned int clam_0_c)
```

- That is right in C. An `enum` is compatible with one integer type (6.7.3.3), and so are the types of functions that differ only in that. The call is defined.
- We write that type, which is not always `unsigned int`:

  | In the header | In our C |
  | --- | --- |
  | `enum plain { A, B };` | `unsigned int` |
  | `enum negative { MINUS = -1 };` | `int` |
  | `enum small : uint8_t { C };` | `unsigned char` |
  | `enum large { D = 0x1ffffffffLL };` | `unsigned long` |
  | `enum __attribute__((packed)) tight { E };` | `unsigned char` |

- The type is the one that clang has, and the C checks each `enum` in what it uses of a header: `CLAM_CHECK_TYPE((enum plain){0}, unsigned int);`.
- Clang's `-fsanitize=function`, which is a part of `-fsanitize=undefined`, reports it all the same, as it compares the names of the types, and not what they are. It does so for the `const` of a result too, as in `const int next(int n)`, which has no meaning in C. In the headers of our tests, a function that makes such a call has `__attribute__((no_sanitize("function")))`.
- To write `enum color`, Core would need a type for it, with a cast wherever one becomes an integer. C can't declare an `enum` ahead either, unless its type is written, as in `enum small : uint8_t;`. So a file that only passes a pointer on, to a type that another module hides, would have to include the header if that type is an `enum` of it. Two headers that conflict would then be an error in a file that uses nothing of one of them.

### A `noescape` of a header is no part of the type

```c
// visit.h
typedef void visit(__attribute__((noescape)) int *at);
static inline void call(visit *f, int *at) { f(at); }
```

```c
// main.clm
module v = #include "visit.h";

void add(int*? at) {
    if (at != nullptr) {
        *at += 1;
    }
}

int main() {
    int x = 0;
    v::call(add, &x);
    return x - 1;
}
```

The attribute says that the function does not keep the pointer. To clang it is a part of the type, so it has an error for `add`, as for any other function of the wrong type:

```
incompatible function pointer types passing 'void (*)(int *)' to parameter of type 'visit *' (aka 'void (*)(__attribute__((noescape)) int *)')
```

- That is the same in the initializer of a struct, in an assignment and behind a pointer. Casts in all these places would also hide a type that is really wrong.
- So the warning is off when `clang` compiles the C, and `C_warnings` has it on when libclang reads it. There we see what clang says: a difference with a `noescape` in it is fine, and any other one raises.

### `restrict` behind a pointer is a part of the type of a function

```c
int first(int* restrict* at) {
    return **at;
}
```

```c
int clam_main_fad58de7_first(int* restrict* clam_0_at_given)
{
    int** clam_0_at = ((int**)clam_0_at_given);
    return (**clam_0_at);
}
```

A variable has no `restrict` behind a pointer, for the reason that is below. So the parameter is put into a variable of the other type. A call casts such an argument to the type of the parameter (`convert_for_function`).

### `restrict` on a parameter itself is no part of a function type in C

Clam tells `int(int* restrict, int)` from `int(int*, int)` ([DESIGN.md](../../DESIGN.md)). C ignores the `restrict` there when it compares two types, as it ignores a `const` there. So it is written only on the parameter of a definition:

```c
int plain(int* a, int n) { return *a + n; }

int call(int* restrict a) {
    int(int* restrict, int)* f = plain;    // gains a `restrict`: another type in Clam
    return f(a, 1);
}
```

```c
extern int clam_main_fad58de7_call(int*);

int clam_main_fad58de7_call(int* restrict clam_3_a)     // the same type as above
{
    int (*clam_4_f)(int*, int);                         // the type of `plain` too
    clam_4_f = (&clam_main_fad58de7_plain);             // no cast, so the C compiler compares them
    int clam_5_tmp = clam_4_f(clam_3_a, 1);
    return clam_5_tmp;
}
```

The declaration of a header can have the `restrict` or not, and the types in the C agree either way. `plain` is called through its own type. The alignment of what a pointer points to is no part of a type in C either, so those two are all that `Core_type.signatures_compatible` leaves out.

If a file imports one function with two types, as two module types show it, the C still has one declaration of it (`Declared_functions.once`), with the parameters that promise the least. Clang goes by the alignment in the last declaration, and would warn of an argument that is right for the other type (`test/cases/codegen/function_at_two_alignments`).

## `void` can be stored

As the result of a function and behind a pointer, `void` is C's own. One that is stored, such as the payload of a case, is `struct clam_void`. It is empty, and has the size 0 in clang and GCC. What a `void*` points to is read and written as one too.

## A struct behind a pointer has only its name in the C

```c
type Inner = struct { int n; };
type Kept = struct { int[2] xs; Inner* inner; };

int first(Kept* k, Inner[]* unused) {
    return k.xs[0];                // looks into a `Kept`, and not into an `Inner`
}
```

```c
struct clam_main_fad58de7_Inner;
struct clam_slice_struct_main_fad58de7_Inner;
struct clam_array2_int;
struct clam_main_fad58de7_Kept;
struct clam_array2_int { int clam_0[2]; };
struct clam_main_fad58de7_Kept { struct clam_array2_int clam_0; struct clam_main_fad58de7_Inner* clam_1; };
```

- A struct is defined if the code needs its size or a member: for a local, a parameter or a result of a function that is defined or called, a place that is read or written, or a member of another such struct. Everything else is only declared. [Aggregates](../../lib/aggregates/aggregates.mli) finds out which is which.
- So the C stays as it is when a struct changes that the module only passes on, and `clang` does not run. That is most of all for the structs behind abstract types, which the module can't look into.
- If one that is needed was left out by mistake, the C would not compile.
- [Core_layout](../../lib/core_layout/core_layout.mli) looks at all that have members in the Core, as a type that is too large is an error also behind a pointer. A struct that another module hides is not among them ([mono.md](mono.md)). If it is too large, that is an error in its own module.



## The C compiler checks qualifiers too

`const` and `volatile` are written wherever Core has them, so a mistake in the compiler shows up as an error in the C.

```c
type Point = struct { int x; int y; };
int read(const Point* p, int* restrict q) {
    const int* x = &p.x;
    int* r = q;
    return *x + *r;
}
```

```c
int clam_quals_6d727f10_read(const struct clam_quals_6d727f10_Point* clam_0_p, int* restrict clam_1_q)
{
    const int* clam_2_x;
    clam_2_x = (&(*clam_0_p).clam_0);
    int* clam_3_r;
    clam_3_r = clam_1_q;
    int clam_4_tmp = clam_add_int((*clam_2_x), (*clam_3_r), clam_file, 5, 15);
    return clam_4_tmp;
}
```

### A cast that C makes by itself is not written

Core has a cast from `int*` to `const int*` or to `void*`. In the C it is left out (`is_implicit`). A cast in the C would hide a `const` that is lost by mistake.

### A member is not `const` in the C

```c
type Named = struct { const int id; int uses; };
Named pick(bool b, Named x, Named y) {
    return b ? x : y;
}
```

The result of `?:` is declared before it gets a value:

```c
    struct clam_fixed_cec315e3_Named clam_3_tmp;
    if (clam_0_b)
    {
        clam_3_tmp = clam_1_x;
    }
```

C gives what is `const` its value only where it is declared, and can't assign to a struct with a `const` member. A variable in a `switch` and the array of a slice literal are declared first too. So the `const` of a member is only in Core: the struct is `{ int clam_0; int clam_1; }` (`pp_member_slot`).

A struct of a header keeps its `const`, as the header has it. There a variable is declared where it gets its value, and a pointer tells apart the two values of a `?:` ([First_values](../../lib/c_backend/first_values.mli)).

### `restrict` is only on a parameter, and in the type of a function

It is a promise about the block that a variable is in. A block in the C can have more in it than in the source, so elsewhere it could promise too much. To leave it out is always allowed.

### `volatile` needs nothing special

C makes any access to a `volatile` place a volatile one. So Core's `read volatile` and `write volatile` are a plain read and assignment. Only their order matters, and that is the order of the statements.

### A bit-field is read as its own type

C may read a bit-field as an `int`. So a read has a cast to the type of the member: `((unsigned int)(*clam_0_f).clam_0)`.

### A converted value goes into a bit-field through a literal

For `wide.bits = 1;`, where the header has `unsigned long bits : 40`, the 1 is an `int` that is checked and then converted:

```c
int clam_2_tmp = ((int)clam_stored_signed(1, 0LL, 1099511627775ULL, clam_file, 4, 17));
(*clam_0_wide).clam_0 = (unsigned long){((unsigned long)clam_2_tmp)};   // GCC does not look into the literal
```

With only the cast, GCC sees the `int` behind it, and warns that the sign may change (`-Wsign-conversion`). It does not look into a literal.

## Constants

```c
const float half = 1.5f;
const double big = 1.0 / 0.0;
const char[] name = "hi";
const char32_t[] wide = U"hi";
int one(int n) {
    return n;
}
int(int)*[2] table = { &one, &one };
long least = -9223372036854775807L - 1;
```

```c
const float clam_consts_70164462_half = (0x1.8p+0f);
const double clam_consts_70164462_big = (__builtin_inf());
struct clam_slice_const_char clam_consts_70164462_name = {((const char*)"hi"), 2UL};
struct clam_slice_const_uint clam_consts_70164462_wide = {((const unsigned int*)U"" U"\x68" U"\x69"), 2UL};
struct clam_array2_function1_int_int clam_consts_70164462_table = {{(&clam_consts_70164462_one), (&clam_consts_70164462_one)}};
long clam_consts_70164462_least = (-9223372036854775807L - 1);
```

- A floating number is written in hexadecimal, which is exact. An infinity or a NaN is a call of a builtin of the compiler.
- A string is C's, with a cast to a pointer to its elements. If they have 16 or 32 bits, it has the prefix `u` or `U` and a literal for each one, as a hexadecimal escape has no end of its own.
- A `?` in it is written as `\?`. Until C23, `??/` was another way to write a backslash, a trigraph, and compilers warn about one in a text.
- C has string literals of up to 4095 characters. A longer text is an array of numbers at the start of the file, `static const char clam_text_1[] = {121, 121, ...};`, which is used by its name ([long_texts.mli](../../lib/c_backend/long_texts.mli)).
- What a module's variable starts as has no type in front of its braces (`without_types`), as `(struct P){1, 2}` is not a constant in C.

## C headers

```c
module c = #include "<errno.h>";
int f() {
    c::errno = 3;
    return c::errno;
}
```

```c
CLAM_LINE_MARKERS_BEGIN
# 1 "clam-headers" 1 3
#include <errno.h>
# 10 "" 2
CLAM_LINE_MARKERS_END
```

- The headers of what a module uses are included after `clam.h`. What they declare is called by its name, in parentheses, so that a macro with parameters and the same name is not used.
- The two lines that start with `# ` make the C compiler take what is between them for system headers (`Writer.header_lines`). A warning in one does not stop the build then, as only the C that is made here is ours to fix.
- A macro is the header's text too, and the C compiler puts it in a line of ours. `#define MASK (id(3) + 1u)` has a conversion that we would not write. So a line that evaluates a macro, or takes the address of one, is marked in the same way. With `-g` it keeps its line of the module, here line 7:

```c
CLAM_LINE_MARKERS_BEGIN
# 7 "main.clm" 3
    unsigned int clam_0_tmp = (MASK);
# 7 "main.clm"
CLAM_LINE_MARKERS_END
```

`C_warnings` has no warning about such a line either: a `printf` in a macro with a wrong format is the header's to fix.

### A struct of a header is the header's

```c
// point.h
struct point { int x; int y; };
typedef struct point point;
extern point origin;
void move(point* p, point by);
```
```c
// hstruct.clm
module c = #include "point.h";

int f(c::point* p, c::point q) {
    c::move(p, q);
    return c::origin.x + q.y;
}
```
```c
int clam_hstruct_32b25726_f(struct point* clam_0_p, struct point clam_1_q)
{
    (move)(((void*)clam_0_p), clam_1_q);          // the struct as it is
    int clam_2_tmp = clam_add_int((origin).x, clam_1_q.y, clam_file, 5, 24);
    return clam_2_tmp;
}
```

The C has no struct of ours for it. C takes a function that is called as an `int(struct ours*)` and defined as an `int(struct point*)` for a mistake, and may read a wrong value if one object is used as two struct types.

`C_headers.struct_in_c` says how to write the type and the names of its members, and `Tags` keeps that (`Of_header`):

| In the header | In the C |
|---|---|
| `struct point { int x; };` | `struct point` |
| `typedef struct { int w; } Size;` | `Size` |
| the type of `corner` in `struct shape { struct { int x; } corner; };` | `typeof_unqual((*(struct shape*)0).corner)` |
| the member `x` | `x`, and not `clam_0` |
| `side` in `struct shape { union { int side; }; };` | `side`, with no step for the union |

- **A header is included for its structs too.** It can be one that the module does not name, as when `tree::shape_of` returns a struct of a header that only `tree` includes (`with_headers_of_structs` in the driver). If the C only needs `struct point*`, it says `struct point;` and includes nothing.
- **An argument has no cast.** C compares its type with that of the parameter. An `unsigned int*` is right for an `enum color*`, as the two are compatible.

### An array in a struct of a header is an array of C's

In Clam it is a value, and in C it is not. This is the only place where the two meet:

```c
// row.h
struct row { int cells[3]; const int id; };
```
```c
// row.clm
module c = #include "row.h";

int[3] cells(struct c::row* r) {
    r.cells[0] = 1;                  // one element: directly
    return r.cells;                  // all of them: copied by their bytes
}

struct c::row made(int[3] cells) {
    struct c::row r = { cells, 7 };  // `id` is `const`, so nothing can be copied in later
    return r;
}
```
```c
struct clam_array3_int clam_row_f1965a85_cells(struct row* clam_0_r)
{
    unsigned long clam_1_tmp = clam_index_signed(0, 3UL, clam_file, 4, 12);
    (*clam_0_r).cells[clam_1_tmp] = 1;
    return (*((struct clam_array3_int*)__builtin_memmove((&(struct clam_array3_int){}), (&(*clam_0_r).cells), sizeof(int [3]))));
}

struct row clam_row_f1965a85_made(struct clam_array3_int clam_2_cells)
{
    struct row clam_3_r = (struct row){{clam_2_cells.clam_0[0], clam_2_cells.clam_0[1], clam_2_cells.clam_0[2]}, 7};
    return clam_3_r;
}
```

It is a place with the form `C_array`, like what is behind an `int[3]*` ([above](#a-pointer-to-an-array-points-to-an-array-of-cs)). No pointer is cast from one struct to another.

### A macro with the name of a member is taken away

```c
// action.h, as `struct sigaction` is in glibc
struct action { union { int handler; long other; } u; };
#define handler u.handler
```

With this macro, `a.u.handler` is `a.u.u.handler` to C. So after the headers come `#pragma push_macro("handler")` and `#undef handler`, for each macro that has the name of a struct or of a member that the module uses (`Tags.hidden_macros`). A line that evaluates a macro of the header has it back for that line, as the other macro can use it.

## Each line knows where it is from

This is needed twice: for a warning that clang has about the C, and for a debugger.

`Writer.within` gives a writer for a part of a source file, and `Writer.within_part` for another part of the same file, as `write_stmt` asks for with each statement. `Writer.line` then notes the number of the line and that part in a [Source_map](../../lib/source_map/source_map.mli), which `emit` returns with the text. A brace belongs to the statement that it is a part of. The one at the end of a function belongs to the one there (`closing_brace`).

### `-g` tells the debugger with `#line`

With `clamc -g`, the same lines are said in the C. This is the end of the C for a function `add` whose second line is `return a[i] + 1;`:

```c
#line 1 "dbg.clm"
int clam_dbg_b1da4861_add(struct clam_slice_int clam_0_a, int clam_1_i)
#line 1
{
    unsigned long clam_2_tmp = clam_index_signed(clam_1_i, clam_0_a.clam_1, clam_file, 2, 13);
#line 2
    int clam_3_tmp = clam_add_int(clam_0_a.clam_0[clam_2_tmp], 1, clam_file, 2, 17);
#line 2
    return clam_3_tmp;
}
```

The C compiler counts on from a `#line` by itself, so there is one only where it would count to another line. `clam_2_tmp` needs none: after line 1 comes line 2.

- `clam build` gives `-g` to both `clamc` and `clang`.
- C's `main` is at the line of the program's, so that a breakpoint on `main` stops there.
- The functions of `clam.h` have no debug information with clang (`CLAM_HELPER`), so a step goes over them.
- A local still has its name in the C, as `clam_0_count`.
- `#line` does not change the line that libclang gives for a warning. That is the line of the C, and is what the `Source_map` is looked up by.

## C's types must be those that the program was checked with

`C_backend.runtime` puts assertions in front of `runtime.c`, one of which is

```c
CLAM_CHECK_LAYOUT(int, 4, 4);
```

They compare C's types with those of `Target`, so that a mismatch stops the C compiler.

# Driver

Every phase is a function from values to values. The driver does what is left: it reads files, gives each phase what it needs, and collects what they report. [driver.mli](../../lib/driver/driver.mli) has a picture of the way of a module.

- `Driver.compile` checks one module and gives its C. That of the program's root ends with C's `main`.
- `Driver.runtime` is the C that a program needs once, and `Driver.header` is `clam.h`, which both include.
- Nothing here runs the C compiler, except to ask where it looks for headers: `clang -E -v`, when a module has to do with C headers. [architecture.md](architecture.md) says why.
- `-fverify-intermediate-code` runs `Core_check` after `Lower` and after `Mono`. So it says which of the two made a mistake.

## Clang's warnings are shown in the module

```c
module c = #include "<stdio.h>";
int main() {
    long count = 1;
    defer count = count;
    if (count > 3) {
        return 1;
    }
    c::printf(c"%d\n", count);
    return 0;
}
```

Clang knows that `%d` is not for a `long`, and we don't look for that. `C_warnings` asks it, and shows what it says at the right place:

```
warning: assignment of a variable to itself
    ┌─ warn.clm:4:11
  4 │      defer count = count;
    │            ^^^^^^^^^^^^^^ has no effect
warning: suspicious format string
    ┌─ warn.clm:8:5
  8 │      c::printf(c"%d\n", count);
    │      ^^^^^^^^^^^^^^^^^^^^^^^^^ 
    = note: clang says: format specifies type 'int' but the argument has type 'long'
```

```
    the C  -->  libclang  -->  line, flag, text
                                 |
                       Source_map: line --> part of the module
                                 |
                       one warning for each part and flag, in our words
```

- libclang parses the C in memory. Headers are looked up as for an import, and `clam.h` is given beside it.
- The text is ours. Clang's is a note where it says more, as for a format or a `deprecated` name. It knows the C only, so for a `lib::Total*` it can say `int *`, though `lib.clmi` hides that a `Total` is an `int`. That is accepted.
- A `deprecated` name of a header is found where the C has it: a function, a variable and a member. There is no warning about a type, as the C names one in many places where the program does not (`C_warnings.is_about_type`), or about an enumerator, which is a number in the C.
- After `#define LIMIT limit`, `old::LIMIT` is another name for the variable `limit`, and the C has `limit`. So there is a warning if `limit` is deprecated. There is none for what any other macro uses, such as `(limit + 1)`, as its line is the header's.
- Clang does not say that a header warns of a call (`__attribute__((warning("careful")))`), as it only reads the C. `Marked_calls` finds such calls in Core.
- The deferred statement is in the C twice, once for each way out. Both copies have one span, so the warning is shown once.
- Such a flag is also turned off for `clang`, as it is up to the program (`C_backend.compiler_flags`). `-Wformat` also turns on `-Wnonnull`, so that has a text too. Only an argument for a `...` still gets it, as the types find any other.
- C that is nested deeper than clang reads, which is 2048 brackets, gets the error `code is nested too deeply`. In a chain of `? :`, each one is in the `else` of the one before in the C, so more than about 2000 of them are an error. A chain of `else if` is flat in the C and has no such limit. Not taken: labels and `goto` in place of braces, for programs that nobody writes.
- Any other error in the C, or a warning about a line that no part of the module asked for, raises. Either is a bug in the compiler.

### A warning that clang has and we don't know is shown as it is

A newer clang can have a warning in `-Wformat` that this one has not. Its flag has no text in `C_warnings` then. The program may well be fine, so the user gets a warning at the right place, and the program is built:

```
warning: clang warns about the C that this is compiled to
  = note: clang says: unused variable 'n'
  = note: clam has no text of its own for `-Wunused-variable` yet: please report this
```

With `-fverify-intermediate-code` it raises. All tests have that option, also the random ones, so that we find it first. It is the user's program or our C that clang warns about, and only someone who looks can tell which.

- **If it is about the program**, give it a text: a constructor of `kind` in `c_warnings.ml`, an arm for its flag in `kind_of_flag`, and one in `diagnostic`. Turn the flag off for `clang` in `C_backend.compiler_flags`, and add a case to `test/cases/run`.
- **If it is about our C**, change what the backend writes.

`clang` parses the C again, as libclang can't generate code. That costs a few milliseconds for each module, and only a run of `clamc` that makes C does it: not `-fsyntax-only` or `--emit-core`.

## The C has to be compiled with our flags

They are `C_backend.compiler_flags`:

| Flag | Why |
|---|---|
| `-std=c23 -D_DEFAULT_SOURCE` | glibc then declares what it does for a plain `clang`, and not only ISO C. The headers are read with the same two (`C_include.dialect`). |
| `-fno-strict-aliasing` | the language has no such rule |
| `-ffp-contract=off` | two floating steps are not made into one |
| `-Werror` and strict warnings | a warning in the C is a bug in the backend |
| `-Wno-psabi` | GCC notes what its version 4.6 passed in another way, for a right program |
| `-pedantic-errors` | the C is that of the standard, see below |
| `-Wno-format` and others | these are about the program, and `C_warnings` has shown the ones that matter |

### The C is C23 with two extensions

`-pedantic-errors` makes an error of what the standard does not allow. There is no option that turns it off, only two exceptions, each where it is used:

| Extension | Used for | How it is allowed |
|---|---|---|
| an empty struct | `void` as a value, and `struct {}` in a module | `__extension__` in front of it |
| a line marker, `# 7 "main.clm" 3` | lines that are a header's | `CLAM_LINE_MARKERS_BEGIN` and `CLAM_LINE_MARKERS_END`, which are pragmas in `clam.h` |

GCC has no option for either of them alone. The pragma turns `-Wpedantic` off from one marker to the other.

`C_warnings` has `-Werror=pedantic`. So clang checks the same, each time that `clamc` makes C, whichever compiler builds it. **Trap:** `-pedantic-errors` does nothing there, after `-Wno-everything`.

One part of it is off in `clam.h`, `-Wformat-pedantic`, as it is about the program and not about our C. By the standard, `%p` prints only a `void*`. In Clam it can print every pointer:

```c
module stdio = #include "<stdio.h>";

int main() {
    int n = 1;
    stdio::printf(c"%p %p\n", &n, main);        // fine: an `int*` and a pointer to a function
    return 0;
}
```

The pointers are passed as they are, and all the systems that Clam is for pass every kind in the same way. The C could have a cast to `void*` for `&n`, if the backend read the format. It has none for `main`, as the standard has no conversion from a pointer to a function to `void*`.

Neither compiler sees what is wrong in a line that is marked as a header's: a call of a macro and the address of one. They also do not look for what is an extension by its meaning and not by its form, such as a call of a function through another type.

# Where to look

1. [c_backend.mli](../../lib/c_backend/c_backend.mli), for the parts of a file, and then `emit` in `c_backend.ml`, which writes them in order.
2. `write_stmt` in `c_backend.ml`, with an arm for each statement of Core, and `rvalue`, with one for each step.
3. [clam.h](../../lib/c_backend/clam.h), for the checks.
4. [aggregates.mli](../../lib/aggregates/aggregates.mli) and [tags.mli](../../lib/c_backend/tags.mli), for the types and their names, and [first_values.mli](../../lib/c_backend/first_values.mli) for the variables that C can't assign.
5. [writer.mli](../../lib/c_backend/writer.mli) and [c_warnings.mli](../../lib/c_warnings/c_warnings.mli), for the way back to the source.

`test/cases/codegen/` has a small module for each feature, with the Core and the C that it becomes beside it.
