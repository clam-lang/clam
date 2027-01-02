# Evaluating at compile time

`Core_eval` runs a `constexpr` function while the compiler runs, where the program needs a constant. It takes the Core of the function, which `Lower.function_alone` makes, and does what each statement says, in order, as the program would. A check that would stop the program stops the evaluation, and `Check` reports it.

```
   int table = triangle(3);
        |
      Check            needs a constant here, finds a call of a `constexpr` function
        |
      Check            checks `triangle`, if it has not yet: a constant in a
                       type can come before it
      Lower            lowers `triangle` alone
        |
      Core_eval        runs its Core with the argument 3
        |
      Check            6, as the value of `table`
```

## One call, step by step

```c
constexpr int triangle(int n) {
    int total = 0;
    for (int i = 1; i <= n; i++) total += i;
    return total;
}

int table = triangle(3);
```

This is the Core of `triangle`, with what each statement leaves in memory:

```
int triangle(int n) {               n          3
  int total;                        total      unset
  total = 0;                        total      0
  {
    int i;
    i = 1;                          i          1
    l3: loop {                      once for each i: 1, 2, 3, 4
      bool %5 = i <= n;
      if (%5) {} else { break l3; }   with i = 4, out of the loop
      total = total + i;            total      1, 3, 6
      i = i + 1;
    }
  }                                 i is freed
  return total;                     the result: 6
}
```

Each statement is a step, and so is each turn of the loop.

## It runs on Core, and not on the typed tree

`Lower` has already decided what the program does: the order in which operands are evaluated, where the copies of a `defer` run, how a `switch` jumps, and which checks there are. An evaluator of the typed tree would decide all of this a second time, and the two would drift apart. On Core, a `constexpr` function does at compile time exactly what its C does when the program runs.

The checks of Core are those of `Check.Constant`, which evaluates the constants that call nothing. Both take the arithmetic from [Arithmetic](../../lib/arithmetic/arithmetic.mli), so that `2147483647 + 1` is an `Overflow` in both.

A floating operator has two rules, `Arithmetic.floating_rule`, and who asks for the evaluation says which. Of the two declarations here, only the first is an error:

```c
constexpr double ratio(double a, double b) { return a / b; }

constexpr double CONSTANT = ratio(0.0, 0.0);   // In_constant: error, this divides by zero
double variable = ratio(0.0, 0.0);             // At_run_time: a NaN
```

`Constant.required` takes `In_constant`, and `Constant.required_of_variable` `At_run_time`. Each gives its rule to the call, and `Constexpr_functions` to `Core_eval.call`. Clang accepts a NaN in the initializer of a variable and not in a `constexpr` constant (`DESIGN.md`, "No floating operation in it divides by zero or gives a NaN").

## Each local is a block of memory, and a pointer is a block and a path

A block holds one value, which can have others in it. Its parts that were never set are `Filled Unset`, and those of `{}` are `Filled Zero`, so an array of a thousand zeros takes no room (`Filled Unset` is never read: `Check` rejects a variable that may be read before it is set, so the evaluator raises if it reads one):

```c
int later() {
    int[4] values = {};               block 2: Parts {} with the rest Zero
    int* p = &values[1];              Pointer { block 2, [ Element 1 of 4 ] }
    values[1] = 7;                    block 2: Parts { 1: 7 } with the rest Zero
    return *p;                        7
}
```

```
   p                    block 2: values
+------------+        +---+---+---+---+
| block 2    |------->| 0 | 7 | 0 | 0 |
| Element 1  |        +---+---+---+---+
+------------+              ^ the path ends here
```

- A path has a step for each member and element: `Field` of a struct or a slice, `Alternative` of a union, `Payload` of an enum union, and `Element` of an array, with its length. A pointer can have the length as its index, past the last element, as `values[4..]` has.
- `p[i]` moves the index at the end of the path. If that leaves the array, the evaluation stops, as C leaves it undefined.
- A pointer knows the type of what it points to. A cast to a pointer of another type than that or `void` stops the evaluation.
- A block is freed at the end of the list of statements that declares it, and a parameter when the call returns. `Lower` declares a variable where it has to live (see [lower.md](lower.md), "What a body of a `switch` declares lasts until its end"), so the end of the list is the end of its life.
- A block knows the slot that its local was declared with, `const` if the program declares it so. A write through a pointer to it, or to a member declared `const`, stops the evaluation (`is_const`). A write without a pointer to what is `const` is its first value, as `Check` allows no other.
- The members of a struct are asked for when the evaluation first goes into one, or compares pointers into it. They are kept for all the evaluations of the file (`Core_eval.bodies`), and so is which structs take no room.
- A string literal is memory of its own, which can be read and not written. The address of an empty slice is `alignof(T)` as a pointer, which points to nothing.

## What stops an evaluation

| Problem | A function that has it |
|---|---|
| `Undefined Overflow`, and every other failed check | `return n + 1;` with `n` the largest `int` |
| `Freed` | `return *local();`, where `local` returns the address of its own variable |
| `Reinterpreted` | `(long*)(&i)` of an `int i`, or a pointer as an integer |
| `Called_as_another_type` | `((long(int)*)f)(1)` of an `int f(int n)`: a call through a pointer to a function of another type, which C leaves undefined. A `restrict` on a parameter itself or on the result does not count (`Core_type.signatures_compatible`) |
| `Inactive_member` | `n.i` of a union that holds `n.f`, or a write to `n.p.x`, a part of a member that it does not hold |
| `Volatile` | any read or write of what is `volatile` |
| `Writes_text` | a write to a string literal, through a cast |
| `Writes_const` | `*(int*)(&i) = 8` of a `const int i`: a write through a pointer to what is declared `const`, after a cast |
| `Not_constant` | `alignof(T)` as a number, the order of pointers to two objects, `==` of a pointer one past the end of an object and one that may start there, or any comparison, also `==`, of a pointer into a string literal or of the address of an empty slice |

A failure has the place of the statement that was running in each function, from the one that was called first to the innermost, where it happened (`places`):

```c
constexpr int divide(int a, int b) { return a / b; }
constexpr int ratio(int n) { return divide(n, 0); }

int none = ratio(1); // in `ratio`: `divide(n, 0)`, in `divide`: `a / b`
```

`Check` needs all of them, as the innermost can be in another file, and an error has to be in the file that is checked ([check.md](check.md), "A call can lead to the functions of other files").

An evaluation also stops when it takes more steps than it may (`Too_many_steps`), so that a loop that never ends stops the compiler, and when it nests more calls than it may (`Too_deep`), so that a recursion that never ends stops before the stack of the compiler is full. If the stack is full first, with a limit that was raised, that is `Stack_full`. And it stops where it calls a function that the caller cannot give it (`Stopped`), as one with an error.

## A body cannot reach outside of the evaluation

`Check` makes sure that the body of a `constexpr` function calls only `constexpr` functions by name, and names no variable of a module. So everything that an evaluation reads, it made itself, or it is an argument, a string literal or a constant. The evaluator raises if it meets a variable of a module: that is a mistake of the compiler.

A call through a pointer can reach any function, as C++20 allows. So the evaluator asks `find` for every function that it calls, and `Check` answers: a `constexpr` function of the module runs, and any other stops the evaluation with ``cannot call non-`constexpr` function `plain` in a constant expression``, at the call in the constant:

```c
int plain(int n) { return n; }

constexpr int calls_through(int(int)* f, int n) {
    return f(n); // fine when it is checked
}

int through = calls_through(plain, 1); // error: `plain` is not `constexpr`
```

## Pointers to objects compare by address where the address is known

`pointer_order` answers `==` and `!=` as C++ does. A pointer is a block and a path of steps into it, and no block has an address, so the evaluator works out from the path where in its block a pointer is:

| Step | Where the part starts |
|---|---|
| `Field` of a struct's member, with no member that takes room before it | where the struct starts |
| `Field` of a later member | after the struct starts |
| `Alternative`, a member of a union | where the union starts |
| `Payload` of an enum union | after the enum union starts, past the tag |
| `Element 0`, or any element of a type that takes no room | where the array starts |
| `Element i` with `i > 0` | after the array starts |

Two pointers into one block are then compared by `order_in_block`. It walks both paths while they take the same steps. Where they part, the steps say which is first, or that they are at one address. Past the end of the shorter path, each step left on the longer one must start where its parent starts for the two to be equal:

```c
type Point = struct { int x; int y; };

constexpr bool starts_together() {
    Point s = {};
    return (void*)&s == (void*)&s.x; // `true`: `s` is the path [], `&s.x` is [Field x], and `x` starts `s`
}

constexpr bool x_then_y() {
    Point s = {};
    return (void*)&s.x == (void*)&s.y; // `false`: the paths part at `x` and `y`, and `y` is after `x`
}

bool together = starts_together(); // `true`
bool apart = x_then_y(); // `false`
```

Two pointers into different blocks are not equal, as two objects do not overlap. The exception is a pointer one past the end of an array, or to a part that takes no room, which `can_touch_another` finds: C leaves where another object starts to the C compiler, so it may start there. The evaluator does not look further at where the other pointer is. In one block, the same check stops two paths that part at different members or elements when either pointer can touch another part. That stops the evaluation with `Not_constant`, as does a freed block, a string literal or the address of an empty slice. What is neither clearly equal nor clearly unequal always stops it. [DESIGN.md](../../DESIGN.md), "What a `constexpr` body can do", has the rule and the alternative.

## Two pointers to functions are never compared

A pointer to a function is `Function` of its name in Core. Before `mono`, two names can stand for one function, so the evaluator cannot say whether two pointers to functions are equal. `pointer_order` stops the evaluation with `Compares_functions` for any two, also for one function with itself. A function and null are not equal:

```c
module counter {
    int get() { return 1; }
}

module type Getter { int get(); }

module viewed : Getter = counter; // `viewed::get` is `counter::get`

constexpr bool same(int()* x, int()* y) { return x == y; }

constexpr bool is_null(int()*? x) { return x == nullptr; }

bool alias = same(viewed::get, counter::get); // error: cannot compare pointers to functions in a constant expression
bool itself = same(counter::get, counter::get); // error: the same
bool none = is_null(counter::get); // `false`
```

`Check` reports `Compares_functions` at the comparison, with the call in the constant, as it reports every other `problem`, but with a message of its own, as the evaluation did nothing wrong.

## Where to look

1. [core_eval.mli](../../lib/core_eval/core_eval.mli), for the values, the pointers and what can stop an evaluation.
2. `stmts` and `stmt` in `core_eval.ml`, a function for the statements, with the blocks that each list declares.
3. `locate` and `project`, which follow a place to a block and a path, and `value_in` and `with_value`, which read and write there.
4. `pointer_order`, which compares pointers, and `order_in_block`, which compares two paths in one block.
5. The tests in `lib/core_eval/test`, a program for each thing above.
