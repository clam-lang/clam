# Lower

`Lower.run` turns a checked module into Core, a small language in which every statement does one step. The checked module is still a tree in the shape of the program. Core is a list of what happens, in order.

```
   typed tree                    Lower                     Core
   ----------------              ----->                    -------------------
   expressions inside                                      one step for each
   one another                                             statement
   for, while, &&, +=, ++                                  loop, if, break
   conversions, checks                                     each is a step
   (Typed.t)                                               (Core.t)
```

It is given only modules with no errors, and raises on `Typed.Invalid`, which stands for something that was reported.

The body of a functor is Core of its own, from `Lower.functors`. `Mono` makes the code of each application from it.

The Core goes to [Mono](mono.md) next, and from there to the [backend](backend.md).

## A program on its way through

This function gives by how much the first number over a limit is over it:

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

Its Core, as `clamc --emit-core` prints it, is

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

This is how it comes about.

**1. The statement.** `for` becomes a `loop`, the only loop that Core has. The initializer goes in front, the condition is tested at the start, and the step `i++` comes at the end. The only way out is a `break` that names the loop. The braces around it all end the life of `i`.

```
    for (init; condition; step) body          init
                                              l3: loop {
                                                test the condition, or break l3
                                                body
                                                step
                                              }
```

**2. The expressions in it.** The condition `xs[i] > limit` is a tree. It is lowered from its leaves up, and each node is one step at most:

```
        >                     i, xs, limit    already there: no statement
       / \                    xs[i]           the index is checked:       %7
   xs[i]  limit               xs.ptr[%7]      a place: no statement
    / \                       that > limit    compared:                   %8
  xs   i
```

**3. The result.** The value of a step goes into a temporary, such as `%7`, for the step that uses it. `%8` is what the `if` tests.

A name with a `#` is something that Clam has no syntax for. Most are checks when the program runs, such as `#check_index`. Arithmetic on integers is checked too, although it is written with only its sign.

## Values, steps and statements

Core is flat, which means that nothing is inside another thing that has to be computed first. There are three parts:

| Part | What it is | Can fail a check? | Example |
|---|---|---|---|
| operand | a value that is already there: a constant, or what is in a place | no | `limit`, `0`, `xs.ptr[%9]` |
| rvalue | one step, which makes a new value from operands | yes | `xs.ptr[%9] - limit` |
| statement | does something, with at most one rvalue | | `int %10 = xs.ptr[%9] - limit;` |

A place is a variable, its root, and a flat list of steps from there, its projections. For a pointer `p` to a struct, Clam's `p.next.count` is

```
    p  --Deref-->  *p  --Member next-->  p->next
       --Deref-->  *p->next  --Member count-->  p->next->count
```

To find a place cannot fail, as the checks were statements before it.

The order of the statements is the order of evaluation, from left to right. Nothing is left for C to order, which would not promise one.

## An expression is a value with statements before it

Lowering `xs[i]` gives two things: the statement that checks the index, and the value `xs.ptr[%7]`. A `'a Core_build.t` is those two together, and `let*` puts one after another. `operand` puts the result of a step into a temporary, unless it is an operand already.

[core_build.mli](../../lib/core_build/core_build.mli) has pictures of this.

## A value is copied if something after it writes

```c
int twice(int a) {
    return a + a++;
}
```

The left `a` is only "what is in `a`". It is read where it is used, which is after `a++`, and would be the new value by then. So it is copied into `%2` first:

```
int twice(int a) {
  int %2 = a;
  int %1 = a;
  a = %1 + 1;
  int %3 = %2 + %1;
  return %3;
}
```

- What can write is a call, or an assignment to anything but a temporary, for example. `hold_if_writes`, `both` and `in_order` in `Core_build` look for that, and `hold` makes the copy.
- If nothing writes, there is no copy, and `a + b` is one step.
- A temporary is never copied again. It is written once, before it is read, which `Core_check` checks.

## The place on the left is found before the right side is evaluated

```c
int next(int* n) {
    *n += 1;
    return *n;
}
void set(int[] xs, int i) {
    xs[i] = next(&i);
}
```

`next` changes `i`, but the element that is written to is the one that `i` named at first. This is `set`:

```
void set(int[] xs, int i) {
  unsigned long %3 = #check_index(i, xs.len);
  int* %6 = xs.ptr;
  int* %4 = &i;
  int %5 = next(%4);
  %6[%3] = %5;
}
```

If the right side can write, `Core_build.hold_place` copies what leads to the place: the last pointer or slice on the way, here into `%6`, and each index that is a variable.

## `&&`, `||`, `?:` and `??` become an `if`

Only one side of these is evaluated. Each side assigns to the same temporary:

```c
bool holds(int*? p, int n) {
    return p != nullptr && *p == n;
}
int or_zero(int*? p, int* other) {
    return *(p ?? other);
}
```

```
bool holds(int* p, int n) {
  bool %2 = p != nullptr;
  bool %3;
  if (%2) { %3 = *p == n; } else { %3 = false; }
  return %3;
}

int or_zero(int* p, int* other) {
  bool %6 = p != nullptr;
  int* %7;
  if (%6) { %7 = p; } else { %7 = other; }
  return *%7;
}
```

`p ?? other` tests `p`, and gives it or `other`. The function that makes all four is `select`.

## A block only says how long variables last

```c
int f(int n) {
    {
        int m = n;
        n = m + 1;
    }
    {
        n = n * 2;
    }
    {
        int k = n;
        return k;
    }
}
```

```
int f(int n) {
  {
    int m;
    m = n;
    n = m + 1;
  }
  n = n * 2;
  int k;
  k = n;
  return k;
}
```

- The first block declares `m`, so it stays.
- The second declares nothing, and is left out. A temporary in it would not count: nothing points to one, so it does not matter how long it lasts. `block_if_declares` decides this.
- The third is the last thing in the function, so `k` lasts until the same place without it. The same goes for a block at the end of a loop, of an arm of an `if` or of another block (`unwrap_last_block`).

## A chain of `else if` is not nested

```c
int sign(int n) {
    int s = 0;
    if (n > 0) {
        s = 1;
    } else if (n < 0) {
        s = -1;
    }
    return s;
}
```

The condition of the `else if` needs a statement of its own, `%4` here, which must run only if the first condition fails. Each `if` comes after the other, in a named block that an arm leaves at its end:

```
int sign(int n) {
  int s;
  s = 0;
  l2: {
    bool %3 = n > 0;
    if (%3) {
      s = 1;
      break l2;
    }
    bool %4 = n < 0;
    if (%4) { s = -1; }
  }
  return s;
}
```

The other way is to put the second `if` inside the `else` of the first. A long chain would then be nested deeper than a C compiler takes. The function is `chain`.

## `continue` is a `break` too

```c
int odds(int n) {
    int total = 0;
    for (int i = 0; i < n; i++) {
        if (i % 2 == 0) {
            continue;
        }
        total += i;
    }
    return total;
}
```

`l3` is the loop, and `l4` is a block around the body alone. `continue` leaves `l4`, so the step `i = i + 1` still runs:

```
int odds(int n) {
  int total;
  total = 0;
  {
    int i;
    i = 0;
    l3: loop {
      bool %5 = i < n;
      if (%5) {} else { break l3; }
      l4: {
        int %7 = i % 2;
        bool %8 = %7 == 0;
        if (%8) { break l4; }
        total = total + i;
      }
      i = i + 1;
    }
  }
  return total;
}
```

Without a `continue` there is no such block. `while` is the same without a step, and `do` tests at the end of the body.

## A `switch` only selects where to go on

In Core a `switch` has no bodies. It has values, and a label to break to for each.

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

```
int weight(int n) {
  int total;
  total = 0;
  l2: {                             <- the program's break leaves this
    l5: {
      l4: {
        l3: {
          switch (n) {
            case 0: break l3;
            case 1: break l4;
            default: break l5;
          }
        }
        total = 1;                  <- after l3: the body of case 0
      }
      total = total + 2;            <- after l4: the body of case 1
      break l2;
    }
    total = 9;                      <- after l5: the body of default
  }
  return total;
}
```

To break out of `l3` is to go on right after it, where the body of the first clause is. That and the `switch` are inside the block for the second clause, and so on. So the end of a body runs into the next one, as in C, with nothing to do for it.

## What a body of a `switch` declares lasts until its end

```c
int f(int n) {
    int[] xs = {};
    switch (n) {
        case 0:
            xs = { 1, 2 };
            [[fallthrough]];
        default:
            return xs[0];
    }
}
```

`xs` points to the array of `{ 1, 2 }`, and is used in the next clause. So the array `%5` is declared in front of everything, at the start of `l3`:

```
int f(int n) {
  int[] xs;
  int* %2 = (int*)alignof(int);
  xs = (int[]){.ptr = %2, .len = 0};
  l3: {
    int[2] %5;
    l7: {
      l4: {
        switch (n) {
          case 0: break l4;
          default: break l7;
        }
      }
      %5 = (int[2]){1, 2};
      int* %6 = &%5[0];
      xs = (int[]){.ptr = %6, .len = 2};
    }
    unsigned long %8 = #check_index(0, xs.len);
    return xs.ptr[%8];
  }
}
```

## A `switch` on an enum union is on its tag

An enum union has a tag, which says which case it holds, and the payload of that case. A struct, a union and an enum union are all a `Core.Adt`, whose body says which it is.

```c
type Shape = enum union {
    int side;
    long area;
    void none;
};
long grown(Shape* s) {
    switch (*s) {
        case .side(n):
            return n;
        case .area(*a):
            *a += 1;
            return *a;
        case .none:
            return 0;
    }
}
Shape empty() {
    return { .none = {} };
}
```

This is the Core of `grown`:

```
long grown(Shape* s) {
  l1: {
    Shape* %2 = s;
    l8: {
      l6: {
        l3: {
          l9: {
            switch (#tag(*%2)) {
              case 0: break l3;
              case 1: break l6;
              case 2: break l8;
              default: break l9;
            }
          }
          #fail "no case";
        }
        {
          int n = %2->side;
          long %5 = (long)n;
          return %5;
        }
      }
      {
        long* a = &%2->area;
        *a = *a + 1;
        return *a;
      }
    }
    return 0;
  }
}
```

- `#tag(*%2)` reads the tag. The payload is a member of the same place, as in `%2->side`.
- `case .side(n)` makes a copy. `case .area(*a)` makes a pointer into the original, so the `+= 1` changes `*s`.
- There is a case for every value that a `Shape` has, so another one is a mistake of the program: `#fail` stops it.

The union has to be in a place, as it is read twice. The result of a call is put in a temporary first. What is `volatile` is copied into one too, as the two reads could otherwise be of different cases:

```c
type Shape = enum union {
    int side;
    long area;
};
long size(volatile Shape* s) {
    switch (*s) {
        case .side(n):
            return n;
        case .area(a):
            return a;
    }
}
```

```
    volatile Shape* %2 = s;
    Shape %3 = read volatile *%2;
```

are its first steps. The tag and the payloads are then read from `%3`. A case that binds a pointer still points into the original.

## An enum is an integer

It has the integer type that is under it. `#to_enum` checks an integer against the values of the enumerators, with a `switch` whose default leads to a `#fail`:

```c
type Color = enum { red, green };
Color pick(long n) {
    return #to_enum(Color, n);
}
```

```
int pick(long n) {
  l1: {
    l2: {
      switch (n) {
        case 0: case 1: break l1;
        default: break l2;
      }
    }
    #fail "no enumerator";
  }
  int %3 = (int)n;
  return %3;
}
```

## A conversion is one of three steps

```c
bool f(short x, double d, int* p) {
    x += 1;
    int n = (int)d;
    bool b = (bool)n;
    return b && (bool)p;
}
```

```
bool f(short x, double d, int* p) {
  int %3 = (int)x;
  int %4 = %3 + 1;
  x = (short)%4;
  int n;
  n = #truncate(int, d);
  bool b;
  b = n != 0;
  bool %7;
  if (b) { %7 = p != nullptr; } else { %7 = false; }
  return %7;
}
```

| To | From | Step |
|---|---|---|
| an integer | a floating type | `#truncate`, which fails if the value does not fit |
| `bool` | anything | a comparison with zero or null |
| anything else | | a cast, which cannot fail |

`x += 1` is computed in `int`, as in C. So what is in `x` is converted to an `int`, and the result back to a `short`. `++` and `--` do the same.

## What goes into a bit-field is checked

```c
type Flags = struct { unsigned char level : 3; };
void raise(Flags* f, int by) {
    f.level += by;
    f.level = by;
}
```

```
type Flags = struct { unsigned char : 3; };

void raise(Flags* f, int by) {
  int %2 = (int)f->level;
  int %3 = %2 + by;
  int %4 = #in_range(%3, 0, 7);
  f->level = (unsigned char)%4;
  int %5 = #in_range(by, 0, 7);
  f->level = (unsigned char)%5;
}
```

An integer is checked before it is converted. The other way round, a sum of 256 would be a 0 that fits.

The check for `+=`, `++` and `--` is put in here, by `stored`, as the result is only known here. For `=` and an initializer, `Check` has put it in the typed tree already.

## An index and the bounds of a slice are checked

```c
int[] middle(int[] xs, int a, int b) {
    return xs[a..b];
}
int third(int[4] xs, int* p, int i) {
    return xs[i] + p[i];
}
```

```
int[] middle(int[] xs, int a, int b) {
  unsigned long %3 = #check_slice_end(b, xs.len);
  unsigned long %4 = #check_slice_start(a, %3);
  unsigned long %5 = %3 - %4;
  int* %6 = &xs.ptr[%4];
  int[] %7 = (int[]){.ptr = %6, .len = %5};
  return %7;
}

int third(int[4] xs, int* p, int i) {
  unsigned long %11 = #check_index(i, 4);
  int %12 = xs[%11] + p[i];
  return %12;
}
```

- `#check_index` gives the index as a `size_t`. An array has a fixed length, so `xs` in `third` is checked against 4. A pointer has no length, so `p[i]` is not checked.
- Of a slice, both bounds are evaluated first. Then the end is checked against the length, and the start against the end.
- A step that can fail a check has the position of its operator in the program, for the message.

## A slice is a struct of a pointer and a length

It has a type of its own in Core, `Slice`, and not `Adt`, the type of a struct, a union or an enum union. That is because no module declares it. `Core_build` has its two members, `slice_pointer` and `slice_length`.

A slice literal is an array with no name, and a slice of all of it:

```c
int first(bool b, int n) {
    int[] xs = b ? (int[]){ n, 2 } : (int[]){};
    return xs[0];
}
```

```
int first(bool b, int n) {
  int[] xs;
  int[] %6;
  int[2] %3;
  if (b) {
    %3 = (int[2]){n, 2};
    int* %4 = &%3[0];
    %6 = (int[]){.ptr = %4, .len = 2};
  } else {
    int* %5 = (int*)alignof(int);
    %6 = (int[]){.ptr = %5, .len = 0};
  }
  xs = %6;
  unsigned long %7 = #check_index(0, xs.len);
  return xs.ptr[%7];
}
```

- The array is a variable and not a temporary, as the slice points to it.
- It is declared without a value, and the `if` moves that declaration in front of itself. So the array lasts as long as the block that the literal is written in. `Core_build.hoisted` finds such declarations.
- An empty literal has no array. It points to the address `alignof(int)`, which is aligned and not null. Core does not work out an alignment, and leaves that to the backend. What `Align_of` holds is a place and not only a type, as a typedef of a C header can align the elements to more: `alignof(alignas(16) struct desc)`.

A loop moves the arrays of its condition and its step in the same way. Here the array of `{ i, i++ }` is used in the next iteration, and is declared in front of the loop:

```c
int f(int n) {
    int[] xs = {};
    int sum = 0;
    for (int i = 0; i < n; xs = { i, i++ }) {
        if (xs.len > 0) {
            sum += xs[0];
        }
    }
    return sum;
}
```

A temporary is not moved. In a loop, it is a new one each time.

## `return` keeps its value while deferred statements run

```c
int f() {
    int n = 1;
    defer n = 0;
    return n;
}
```

```
int f() {
  int n;
  n = 1;
  int %1 = n;
  n = 0;
  return %1;
}
```

The value goes into `%1` before `n = 0` runs. That is all that is left to do for `defer` here, as `Check` has put the copies of what is deferred at the other ways out. So one statement can be lowered several times, and gets new locals and labels each time.

## A variable is declared before its initializer

```c
int f(int n) {
    int x = n;
    return x;
}
```

```
int f(int n) {
  int x;
  x = n;
  return x;
}
```

A variable is in scope in its own initializer, so it has to be there first.

This is why a `const` local is not `const` in Core: it is assigned after it is declared. `Check` has already seen to it that the program does not assign to it again, and `Core_check` rejects a local that is `const`. But a pointer to it has a type with the `const`, so its address is cast:

```c
int g(int n) {
    const int x = n * 2;
    const int* p = &x;
    return *p;
}
```

```
int g(int n) {
  int x;
  x = n * 2;
  const int* p;
  int* %3 = &x;
  p = (const int*)%3;
  return *p;
}
```

A parameter and a variable of the module keep their `const`.

## The parts of a struct are evaluated as written, and then put in place

```c
type Point = struct { int x; int y; };
Point turned(int a, int b) {
    return { .y = a, .x = b };
}
```

```
type Point = struct { int; int; };

Point turned(int a, int b) {
  Point %2 = (Point){b, a};
  return %2;
}
```

`a` is evaluated first, as it is written first. The typed tree has the values in that order, and a `layout` that says where each goes.

A struct of a C header can have a member without a name, and C has no name for the type of that one either. So no value of it is made. The struct starts with zeros there, and then each part that has a name gets its value (`in_steps` in `operation.ml`):

```c
// shape.h
struct shape {
    struct { int x; } corner;
    union { int side; float radius; };
};
```
```c
module c = #include "shape.h";

int f(int n) {
    struct c::shape s = { { n }, .side = n };   // `side` is in the union
    return s.corner.x + s.side;
}
```

```
  struct@(tag shape.0) %3 = (struct@(tag shape.0)){n};
  struct shape %2;
  %2 = (struct shape){%3, (struct@(tag shape.2)){}};
  %2._1.side = n;
  s = %2;
```

A struct of Clam is made in the same way, as in the body of a functor it can stand for one of a header. Braces inside of braces are only one list here (`without_inner_braces`): `{ { n }, { n } }` would otherwise have a value for the union.

## Qualifiers are part of a type

Core keeps the `const`, `volatile` and `restrict` of the program, where `Ty` has them:

- A pointer or a slice has the access to what it points to. A pointer has its `restrict` too.
- A `Core.slot` is what a variable, a member or a payload holds: a type, and the access to the place itself.
- A member of a `const` struct is `const`, whatever its own slot says. `Core_type.of_place` adds the access to what a place is in.
- Beside each access is the alignment, if a typedef of a C header gave another one than the type has.
- To read a pointer that is `restrict` gives one that is not, as in C (`Core_type.drop_outer_restrict`).

`Core_check` compares qualifiers like the rest of a type. It rejects an assignment to anything with a `const` in it. The one exception is a whole local, which gets its first value from one. It also rejects a plain read or assignment of what is `volatile`.

### An address says how its place is aligned

```c
// own.h
struct desc { unsigned long addr; unsigned int len; };
typedef struct desc desc_t __attribute__((aligned(16)));
```

```c
// main.clm
module own = #include "own.h";

own::desc_t* second(own::desc_t[2]* both) {
    return &(*both)[1];        // at a multiple of 16, as an element has 16 bytes
}
```

To see that, one has to know the size of an element. `Core_type` gives the type of every place and operand, and does not know sizes. So it gives a part of a place the alignment that it has for certain, here that of a `struct desc`, 8. An `Address_of` has the slot of its place itself, with the alignment 16 that `Check` found.

`Core_check` does work out the sizes, so a slot that promises too much is an error there. It has to look at one only if the alignment around it is not the type's own.

### Another view of a pointer is a cast, unless Core has one type for both

```c
const int[] seen(int[] xs) {
    return xs;
}
void* any(int* p) {
    return p;
}
int*? maybe(int* p) {
    return p;
}
```

```
const int[] seen(int[] xs) {
  const int* %1 = (const int*)xs.ptr;
  const int[] %2 = (const int[]){.ptr = %1, .len = xs.len};
  return %2;
}

void* any(int* p) {
  void* %4 = (void*)p;
  return %4;
}

int* maybe(int* p) {
  return p;
}
```

- To add a `const` is a cast, as the types differ. So is `void*`.
- `int*` and `int*?` are one type in Core, so `maybe` does nothing.
- An `int[]` and a `const int[]` are two structs, so the slice is made again from its pointer and its length (`retyped`).

### To read what is `volatile` is a statement

```c
int f(volatile int* at) {
    *at = 1;
    return *at + *at;
}
```

```
int f(volatile int* at) {
  write volatile *at = 1;
  int %1 = read volatile *at;
  int %2 = read volatile *at;
  int %3 = %1 + %2;
  return %3;
}
```

A read of it is an effect. As a statement it happens once, and in order with the others.

## A call is of a pointer to a function

```c
extern int putchar(int c);
int twice(int(int)* f, int n) {
    return f(f(n));
}
int g(int n) {
    return twice(&putchar, n);
}
```

```
import int extern::putchar(int);

int twice(int(int)* f, int n) {
  int(int)* %3 = f;
  int %2 = f(n);
  int %4 = %3(%2);
  return %4;
}

int g(int n) {
  int %6 = twice(&extern::putchar, n);
  return %6;
}
```

- For a function that is called by its name, that pointer is a constant (`call_by_name`).
- `f` is held in `%3`, as the call in the argument could change it.
- The call has the signature of the function. `Core_check` checks the arguments against it, and compares it with the import of the function. A function from a C header has no import, so there only the number of parameters is compared.

A macro of a C header can stand for an expression. One that stands for a value is called, with no arguments. One that stands for a place, such as `errno`, has its address taken once for each use:

```c
module c = #include "<errno.h>";
int f() {
    c::errno = 3;
    return c::errno;
}
```

```
int f() {
  int* %0 = &header::errno;
  *%0 = 3;
  int* %1 = &header::errno;
  return *%1;
}
```

## `void` has one value

It is a type in Core like the others, `Core.Void`, and its value is `Zero Void`. That is what `return;` returns, and the payload of a case that has none. C's `void*` is a pointer to it.

```c
void done(int n) {
}
void f(bool b, int n) {
    b ? done(n) : done(1);
}
```

```
void f(bool b, int n) {
  if (b) { done(n); } else { done(1); }
}
```

A call, a cast or a conditional of type `void` is lowered to what it does. If something still asks for its value, that is `Zero Void`, so a call never declares a local of type `void`.

## An abstract type is only behind a pointer

With this `stack.clmi`

```c
type Stack;
Stack* make();
int depth(const Stack* s);
```

and

```c
module stack = #include "stack";
int f(int(stack::Stack)* unused) {
    stack::Stack* s = stack::make();
    return stack::depth(s);
}
```

`Lower` makes this Core, in which `Mono` then puts what a `Stack` is ([mono.md](mono.md)):

```
import stack::Stack* make();
import int depth(const stack::Stack*);

int f(int(stack::Stack)* unused) {
  stack::Stack* s;
  stack::Stack* %2 = make();
  s = %2;
  const stack::Stack* %3 = (const stack::Stack*)s;
  int %4 = depth(%3);
  return %4;
}
```

The type is a `Core.Abstract`, with the symbol that it has in `stack`. A value can only be a pointer to one. But `unused` points to a function that takes one by value, and that is allowed, as nothing here calls it.

## What a module type gives a module is left for `Mono`

```c
module type Output {
    int puts(const char* text);
}
module out : Output = other;
```

Say `other` is a module that has such a `puts`.

- `out::puts` can be C's or be written in Clam, and only the module `other` says which. So `Lower` uses every function and variable of such a module as one of Clam's, also if the module type says `extern` (`State.global_of`).
- `Lower.realized` says what each of them really is, in the types and names of Core. [mono.md](mono.md) shows what `Mono` does with that.
- `Lower.run` leaves out the structs that are written in a module type, as no value has one for its type.

This module shows the last one. It has three structs, and its Core has one:

```c
module type Ord {
    type Key;
    type Pair = struct { Key* first; Key* second; };
    int compare(Pair* pair);
}
module type Ints = Ord<Key = int>;
type Own = struct { int n; };
int read(Own own) {
    return own.n;
}
```

```
type Own = struct { int; };

int read(Own own) {
  return own.n;
}
```

## The value of a module's variable is not computed

There are no statements before the program starts. So the value is one `Core.static`, the only value in Core that can have others inside it. It is made from what `Check.Constant.eval` found (`Constant.static` in this library).

```c
type A = struct { int x; int y; };
type B = struct { int x; int y; };
A a = { 1, 2 };
int* y = &a.y;
int* z = &((B*)(&a)).y;
int[] evens = { 2, 4 };
const void* p = &a;
```

```
type A = struct { int; int; };
type B = struct { int; int; };

int[2] %0 = (int[2]){2, 4};
A a = (A){1, 2};
int* y = &a.y;
int* z = &((B*)&a)->y;
int[] evens = (int[]){.ptr = &%0[0], .len = 2};
const void* p = (const void*)&a;
```

- An address is of a variable or of a part of one, which `Core_check` checks. It can also start at what a cast of an address points to, as for `z` (`Variable_at`).
- The array that `evens` points to becomes a variable of its own, `%0`, in front of the one that it is for. Its symbol has an index that nothing in the module has, from `Typed.next_index`, which `Resolve` counts. Its name is a number, which no name in a program is.
- A cast is there only if the program has one, or a coercion such as that of `p` to a `void*`. `Check.Constant.eval` has recorded it, as an `As` in the path of an address, or as the type of a string or a function.
- `Lower` never adds a cast only to make a constant fit its variable. That would hide a wrong address from `Core_check`.

## Arithmetic on floating types is not checked

```c
double f(double x, double y) {
    return -x + y;
}
int g(int n) {
    return -n;
}
```

```
double f(double x, double y) {
  double %2 = -x;
  double %3 = %2 + y;
  return %3;
}

int g(int n) {
  int %5 = 0 - n;
  return %5;
}
```

Nothing is undefined there, so these steps cannot fail and have no position. `-x` is a step of its own and not a subtraction from zero, which would lose the sign of a zero. The negative of an integer is `0 - n`.

## Types are stored twice on purpose

Many a step has the type of its operand, although the operand gives it too. The first comes from the typed tree, and the operand is lowered apart from it. So `Core_check` finds a mistake in either, when it compares them.

A temporary has the type that `Core_type.of_rvalue` gives for its value. The type of a member is looked up in the struct that its place has, and stored in the projection.

## Every statement knows where it is from

A statement has as its span the innermost expression or statement of the program that it was made from. If clang warns about a line of the C, that is where the warning is shown. The copies of a deferred statement have the same span. The text of Core does not show spans.

`State.within` gives the state for a smaller part of the source, and `Core_build.emit` puts the span on each statement that it makes.

## What the interface defines is lowered with it

```c
// table.clmi
type Key;

constexpr bool is_none(Key*? key) { return key == nullptr; }
```
```c
// table.clm
type Key = int;
```

The Core of `table` has the function, though nothing in `table.clm` uses it, as other modules call it at run time and only declare it:

```
bool is_none(int* key) {
  bool %1 = key == nullptr;
  return %1;
}
```

`Lower.inherited` makes it from the function that the check of the `.clmi` left. That function has the types that the `.clmi` knows, so it is lowered with those, and then `with_types` puts an `int` for `Key` everywhere in its Core. `Lower.run` puts what comes out before the functions of the `.clm`. Its positions are in `table.clmi`, for `#line` and for the messages of checks that fail.

There is one definition, so the function has one address in the whole program. The alternative, a `static` copy in each module that calls it, would give it as many addresses as there are copies.

## A function can be lowered alone

`Check` runs a `constexpr` function where a constant is needed, which can be while the types of the module are still being read, so `Lower` must not need the rest. `Lower.function_alone` lowers one checked function. It asks only what a name of the module is declared as, as `Lower.run` does for each function:

```c
type Point = struct { int x; int y; };
type Line = struct { Point from; Point to; };
type Unused = struct { long z; };
int width(Line line) { return line.to.x - line.from.x; }
```

```
type Point = struct { int; int; };
type Line = struct { Point; Point; };

int width(Line line) {
  int %1 = line.to.x - line.from.x;
  return %1;
}
```

The declarations of `Point` and `Line` do not come with the function. They are shown to make the text complete. The evaluator asks for the members of a struct when it goes into a value of one, which `Lower.body_alone` converts. So `Unused` is never converted, and each other struct once for the file (`Core_eval.bodies`).

Before, each function had a map of the structs that it names and of all that these lead to, also through pointers. That is quadratic for structs that point to each other: of 4000, each with a pointer to the one before, the last function had all 4000. These took 5.7 s, and now take 0.36 s.

What is converted is only the members, and not the whole declaration. That has a number among the structs of its name in the module (see [Struct_numbers](../../lib/lower/struct_numbers.mli)), which needs every struct to be counted, and the evaluator does not need it.

A function makes no variable of its module: the array of a slice literal in it is a local. So nothing else comes with it, except the list of its locals that the program declares `const` (`declared_const`). They are not `const` in Core, as they get their first value by an assignment, but the evaluator must stop at a write through a pointer to one (see [core_eval.md](core_eval.md)).

## Where to look

[lower.mli](../../lib/lower/lower.mli) is the only module that others see. It has the functions, the variables and the imports of a module, and the table for `Mono`. The others are listed so that each uses only the ones above it:

| Module | What it does |
|---|---|
| [Lower_type](../../lib/lower/lower_type.mli) | types |
| [State](../../lib/lower/state.mli) | the names, structs and arrays of the module, and the part of the source that is being lowered |
| [Block](../../lib/lower/block.mli) | when statements need a block, and how it is left |
| [Constant](../../lib/lower/constant.mli) | constants, and the values of variables |
| [Operation](../../lib/lower/operation.mli) | conversions, arithmetic, reads and writes, on values that are already there |
| [Expression](../../lib/lower/expression.mli) | expressions and places |
| [Statement](../../lib/lower/statement.mli) | statements |

To understand the code, read these in order:

1. [core.ml](../../lib/core/core.ml), for what comes out.
2. [core_build.mli](../../lib/core_build/core_build.mli), for how statements are put together and when a value is held.
3. `rvalue` and `place` in `expression.ml`, with an arm for each kind of expression.
4. `stmt` in `statement.ml`, and then `loop`, `chain` and `switch`, which have pictures.

The modules in `test/cases/codegen/` are small ones for each feature, with their Core and their C beside them.
