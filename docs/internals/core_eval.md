# Evaluating at compile time

`Core_eval` runs a `constexpr` function while the compiler runs, where the program needs a constant. It takes the Core of the function, which `Lower.function_alone` makes, and does what each statement says, in order, as the program would. A check that would stop the program stops the evaluation, and `Check` reports it.

```
   int table = triangle(3);
        |
      Check            needs a constant here, finds a call of a `constexpr` function
        |
      Check            checks `triangle`, if it has not yet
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

## Each local is a block of memory, and a pointer is a block and a path

A block holds one value, which can have others in it. Its parts that were never set are `Filled Unset`, and those of `{}` are `Filled Zero`, so an array of a thousand zeros takes no room:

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
- A string literal is memory of its own, which can be read and not written. The address of an empty slice is `alignof(T)` as a pointer, which points to nothing.

## What stops an evaluation

| Problem | A function that has it |
|---|---|
| `Undefined Overflow`, and every other failed check | `return n + 1;` with `n` the largest `int` |
| `No_case` | a `switch` on an enum value that no `case` has |
| `Unset_value` | a read of a part that was never set |
| `Freed` | `return *local();`, where `local` returns the address of its own variable |
| `Reinterpreted` | `(long*)(&i)` of an `int i`, or a pointer as an integer |
| `Inactive_member` | `n.i` of a union that holds `n.f` |
| `Volatile` | any read or write of what is `volatile` |
| `Writes_text` | a write to a string literal, through a cast |
| `Not_constant` | `alignof(T)` as a number, or the order of pointers to two objects |

Each is reported at the statement where it happened, in the innermost function.

An evaluation also stops when it takes more steps than it may (`Too_many_steps`), so that a loop that never ends stops the compiler. And it stops where it calls a function that the caller cannot give it (`Stopped`), as one with an error.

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

## Two functions of different names are different only if the module defines both

A pointer to a function is `Function` of its name in Core. Before `mono`, two names can stand for one function, so the evaluator cannot always say whether two pointers are equal:

```c
module counter {
    int get() { return 1; }
}

module type Getter { int get(); }

module viewed : Getter = counter; // `viewed::get` is `counter::get`

int local() { return 2; }

constexpr bool same(int()* x, int()* y) { return x == y; }

bool two = same(counter::get, local); // `false`
bool alias = same(viewed::get, counter::get); // error: cannot compare pointers to `viewed::get` and `counter::get` in a constant expression
```

`function_order` decides:

| The two names | The result |
|---|---|
| one name, as `counter::get` twice | equal |
| a function and null | not equal |
| both `Defined_here`, as `counter::get` and `local` | not equal |
| any other, as `viewed::get` and `counter::get` | the evaluation stops with `Maybe_same_function` |

The evaluator does not know what the module defines, so `call` asks `identity` for each name, as it asks `find` for each function that it calls. `Check` answers `Defined_here` for a function of Clam whose symbol is of this module, with the owner `In_file`. That leaves out what a module type, a functor, another module or C gives. An argument of the call gives a function of C as a symbol of Clam too, so `Check` looks at its linkage as well.

`Check` reports `Maybe_same_function` at the comparison, with the call in the constant. It names the functions there, as only it knows which module is this one: `shape::area` for a function of an included module, and `puts` for one of C.

## Where to look

1. [core_eval.mli](../../lib/core_eval/core_eval.mli), for the values, the pointers and what can stop an evaluation.
2. `stmts` and `stmt` in `core_eval.ml`, a function for the statements, with the blocks that each list declares.
3. `locate` and `project`, which follow a place to a block and a path, and `value_in` and `with_value`, which read and write there.
4. `pointer_order` and `function_order`, which compare pointers, and `identity` and `path_of_global` in [check.ml](../../lib/check/check.ml), which say which functions the module defines and how a message names them.
5. The tests in `lib/core_eval/test`, a program for each thing above.
