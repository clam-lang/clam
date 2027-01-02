# Architecture

The compiler takes a file of Clam through a row of phases, each of which makes something simpler out of what the one before it made. The last one writes C. This is where to start reading: first one program on its way through all the phases, then what holds for all of them.

```
              add.clm
                 |
   Lexer         v   tokens
   Parser        v   tree                       is it Clam at all?
   Modules       v   names of the top level     what does the file declare?
   Resolve       v   names in functions         what does each name stand for?
   Interface     v   types of the top level
   Check         v   typed tree                 do the types fit?
   Lower         v   Core                       what happens, step by step?
   Mono          v   Core                       what is each name really?
   C_backend     v   C
              add.c
```

## One program through every phase

This is `add.clm`:

```c
long add(long total, int[] xs, int i) {
    return total + xs[i];
}
```

`int[]` is a slice: a pointer to the first element and a length. Three things happen here that the program does not write out. The index is checked against the length, the `int` is converted to a `long`, and the addition is checked for an overflow. Watch where each of them appears.

### Tokens

The text is cut into words and signs. Each token knows its line, its column and whether a space comes before it. These are the ones of the second line:

```
2:4  return     2:11 total     2:17 +      2:19 xs
2:21 [          2:22 i         2:23 ]      2:24 ;
```

Lines are counted from 1 and columns from 0. Document: [lexer.md](lexer.md). Code: [lib/lexer](../../lib/lexer/lexer.mli).

### Tree

The parser finds the structure. This is the part of the tree for the `return`:

```
ReturnStmt
  'return'
  EBinary
    EPath
      Path 'total'
    '+'
    EIndex
      EPath
        Path 'xs'
      '['
      EPath
        Path 'i'
      ']'
  ';'
```

Every token is still in it, also the brackets and the semicolon. The parser knows nothing about `total` but its spelling. Document: [parser.md](parser.md). Code: [lib/parser](../../lib/parser/parser.mli), with the tree in `lib/cst` and typed views of it in `lib/ast`.

### Names

Each thing that is declared gets a symbol, which is a module and a number. From here on it is known by that and not by its text. `Modules` gives the first number to what the top level declares, here the function `add`. `Resolve` goes on with the parameters and locals, and finds what each use of a name stands for. The numbers on the left are offsets in the file:

```
14 defines add:total#1
27 defines add:xs#2
35 defines add:i#3
51 uses add:total#1
59 uses add:xs#2
62 uses add:i#3
```

After `Resolve`, `Interface` reads the types of the top level: `add` takes a `long`, an `int[]` and an `int`, and gives a `long`.

| Phase | Document | Code |
|---|---|---|
| `Modules` | [modules.md](modules.md) | [lib/modules](../../lib/modules/modules.mli) |
| `Resolve` | [resolve.md](resolve.md) | [lib/resolve](../../lib/resolve/resolve.mli) |
| `Interface` | [check.md](check.md) | [lib/interface](../../lib/interface/interface.mli) |

### Typed tree

The check gives every expression a type, and puts in what the program leaves out:

```
Return
  Arith Add : long
    |-- lhs   Load (Variable total) : long
    +-- rhs   Convert : long                not in the program
                Load : int
                  Element
                    |-- base    In_slice
                    |             Load (Variable xs) : int[]
                    +-- index   Load (Variable i) : int
```

The `Convert` is the conversion from `int` to `long`. `In_slice` says that what is indexed has a length, so the index has to be checked. Document: [check.md](check.md). Code: [lib/check](../../lib/check/check.mli), with the tree in [lib/typed](../../lib/typed/typed.ml).

### Core

The tree becomes a list of steps, in the order in which they happen. This is what `clamc --emit-core add.clm` prints:

```
long add(long total, int[] xs, int i) {
  unsigned long %3 = #check_index(i, xs.len);
  long %4 = (long)xs.ptr[%3];
  long %5 = total + %4;
  return %5;
}
```

The check of the index is now a step of its own. A name with a `%` is a temporary, which holds the result of one step. Document: [lower.md](lower.md). Code: [lib/lower](../../lib/lower/lower.mli), with Core in [lib/core](../../lib/core/core.ml).

### Core again

A module can be given a module type, as `module s : Shape = shape;`. `Mono` puts `shape::sum` wherever the Core has `s::sum`. There is nothing of the kind in `add.clm`, so its Core stays as it is. What `--emit-core` prints is the Core after this phase.

Document: [mono.md](mono.md). Code: [lib/mono](../../lib/mono/mono.mli).

### C

Each step becomes a line of C. This is what `clamc add.clm` prints, without the start of the file, and with the longest lines broken:

```c
long clam_add_34ec78fc_add(long clam_0_total, struct clam_slice_int clam_1_xs,
                           int clam_2_i)
{
    unsigned long clam_3_tmp =
        clam_index_signed(clam_2_i, clam_1_xs.clam_1, clam_file, 2, 22);
    long clam_4_tmp = ((long)clam_1_xs.clam_0[clam_3_tmp]);
    long clam_5_tmp = clam_add_long(clam_0_total, clam_4_tmp, clam_file, 2, 18);
    return clam_5_tmp;
}
```

A check is a call of a small function in `clam.h`. `2, 22` is the line and the column that it names if it fails. The `7432e550` is made from the path of the file, so it is another one on your machine. Document: [backend.md](backend.md). Code: [lib/c_backend](../../lib/c_backend/c_backend.mli).

### Around the phases

| What | Document | Code |
|---|---|---|
| The driver, which reads the files and runs the phases | [backend.md](backend.md) | [lib/driver](../../lib/driver/driver.mli) |
| The attributes of C23, such as `[[nodiscard]]` | [attributes.md](attributes.md) | [lib/attributes](../../lib/attributes/attributes.mli) |
| C headers that a module includes | [c_headers.md](c_headers.md) | [lib/c_headers](../../lib/c_headers/c_headers.mli) |
| Running a `constexpr` function at compile time, on its Core | [core_eval.md](core_eval.md) | [lib/core_eval](../../lib/core_eval/core_eval.mli) |
| The operators on numbers, which both evaluators of constants use | [core_eval.md](core_eval.md) | [lib/arithmetic](../../lib/arithmetic/arithmetic.mli) |
| What a check made of each interface, kept for the next check | [interface_artifacts.md](interface_artifacts.md) | [lib/interface_artifact](../../lib/interface_artifact/interface_artifact.mli) |
| `clam`, which builds whole programs | [build.md](build.md) | `bin/clam`, [lib/build_plan](../../lib/build_plan/build_plan.mli) |
| Which C compiler is used, and where it looks for headers | | [lib/c_compiler](../../lib/c_compiler/c_compiler.mli) |
| Running other programs, such as ninja and `clang` | | [lib/process](../../lib/process/process.mli) |
| What the names of a file stand for, as the phases noted it while they resolved them | [semantic.md](semantic.md) | [lib/named](../../lib/named/named.mli) |
| Questions about the names of a program: what a name stands for, where it is declared and defined, and which names are the same thing | [semantic.md](semantic.md) | [lib/semantic](../../lib/semantic/workspace.mli) |
| The language server, which converts the requests of an editor to those questions | [lsp.md](lsp.md) | `lib/lsp` |

## The whole plan

Every phase exists, for the steps that are done (see "Order of work"). These are all of them, with what they are for in the end:

```
source -> lex -> parse -> CST/AST
  -> modules    module-level names, aliases, signatures, functor headers,
                module switches
  -> interface  the types of what is declared at the top level, which is what
                other modules may depend on
  -> resolve    names in bodies bound to symbols
  -> check      types, coercions, narrowing, inference, members, method calls
  -> lower      to Core, a small typed IR, still generic
  -> mono       ascribed modules replaced by what they are made from,
                generics and functors instantiated
  -> backend    one C file for each module, and a second one if it applies
                functors
  -> link       clang compiles each C file, and links them
```

- `modules` comes before `resolve` because resolving `counts::Map` will need the contents of `coll::sorted_map(word_ord)`, and a module switch needs `target::os` evaluated.
- `modules` reports that a module switch is not implemented.
- `mono` replaces ascribed modules, and makes the code of functors ([mono.md](mono.md)). It does nothing for generics so far.
- The backend writes a C file for each module. The code of the functors that a module applies is in another one, as it changes with the files of the functors ([build.md](build.md)).

## Backends can be exchanged

A backend takes Core in which nothing is generic any more. The first one writes C, and LLVM is the eventual one.

So Core does not depend on C. It says itself what each operation does, and does not inherit what C leaves undefined. An addition of two `int`s in Core is one that is checked, whatever the language that it is written in later.

## Core

[lower.md](lower.md) shows how each construct of Clam becomes Core. This is what Core is and why.

### Control flow is structured

Core has blocks, `if`, `loop`, `switch` and `break` out of a named block. This is a loop that is left early:

```c
int first_free(int n) {
    while (n < 100) {
        if (n % 7 == 0) {
            break;
        }
        n++;
    }
    return n;
}
```

becomes

```
int first_free(int n) {
  l1: loop {
    bool %3 = n < 100;
    if (%3) {} else { break l1; }
    int %5 = n % 7;
    bool %6 = %5 == 0;
    if (%6) { break l1; }
    n = n + 1;
  }
  return n;
}
```

- Clam has no `goto`, so this is enough for every function.
- Locals are mutable, and their address can be taken. The LLVM backend will put each in a stack slot, and leave it to LLVM's `mem2reg` to find SSA form.
- There is no control-flow graph. If something needs one, it is built from Core after `mono`. That could be an optimiser of our own, a native backend, coroutines or an analysis of lifetimes.

### Sugar is gone

`lower` removes what is only a shorter way to write something. `for`, `while` and `do` all become `loop`, and conversions and checks of bounds are steps that can be seen. A method call will become a call, when there are methods.

### A `defer` is copied to each way out

```c
void done(int n) {
}
int f(int n) {
    defer done(n);
    if (n > 3) {
        return 1;
    }
    return n;
}
```

has two ways out, so the Core of `f` has two calls of `done`:

```
int f(int n) {
  bool %3 = n > 3;
  if (%3) {
    done(n);
    return 1;
  }
  int %4 = n;
  done(n);
  return %4;
}
```

- What is deferred runs innermost first, and after the value of the `return` is computed: `%4` is there before the call.
- Which ones run at an exit is known from the source. `check` makes the copies and not `lower`, as what is known, such as which pointers are not null, differs at each exit.
- If the copies ever get too big, the exits can share one copy, and switch on a saved destination after it.

### A type is stored only where nothing else gives it

A null, a global variable, a member and a cast say their type. The type of `total + %4` follows from its parts, and [Core_type](../../lib/core_type/core_type.mli) works it out from the value or the place alone.

So a backend never has to look a type up in a table. And a type that is stored can seldom disagree with what it is stored on.

### `Core_check` finds mistakes of the compiler

[Core_check](../../lib/core_check/core_check.mli) goes through the Core that `Lower` makes, and again through what `Mono` makes of it, and compares the types: both sides of a comparison or an assignment, arguments with their parameters, and what is stored on a node with the structs and the imports.

No program can cause an error there, so it runs only with `-fverify-intermediate-code`, a flag of `clamc` and `clam`. Clang has a flag of that name for LLVM's code. The test cases are always run with it.

It checks locals too:

| Checked | Not checked |
|---|---|
| a local is in scope, and is used as it was declared | a variable of the program has a value where it is read |
| a temporary gets its value once, before it is read, on every path | the label of a `break` is in scope |
| nothing points to a temporary | |

### Core has a text

[Core_text](../../lib/core_text/core_text.mli) writes it for `clamc --emit-core`, for the tests of `lower` and for the errors of `Core_check`. Where Clam has the same thing, the text is Clam's. Every block that is in the tree is printed.

| Text | What it is |
|---|---|
| `%4` | a local that `lower` made: a temporary, or the array that a slice points to |
| `x%1` | one of several locals called `x` |
| `main::S@38` | one of several types called `S`, by the offset of its body |
| `stack::Stack` | an abstract type |
| `l2` | a label |
| `p->a` | exactly `(*p).a` |
| `(int[2]){1, 2}` | a value made of others, as Clam's compound literal |
| `(int[]){.ptr = p, .len = n}` | a slice |
| `#check_index(i, 3)`, `#tag(s)` | what Clam has no syntax for. It is written like a macro, as no function can have such a name. |

What a module defines itself is not listed among its imports. `editors/tree-sitter-clam-core` is the grammar of this text.

## Order of work

A thin slice goes through every phase to a running program first. Features are then added one at a time, each through every phase and with end-to-end cases.

| Step | What | |
|---|---|---|
| 1 | The slice: functions, `int` and `bool`, locals, statements, calls, `extern`, two files joined by `#include` with a `.clmi` for one of them, and the C backend | done |
| 2 | Structs and pointers | done |
| 3 | Every integer type, with casts | done |
| 4 | Arrays and slices | done |
| 5 | `const` and string literals | done |
| 6 | Abstract types of a `.clmi`. Those of a module type come with functors. | done |
| 7 | C headers | done |
| 8 | Floating types | done |
| 9 | Function pointers | done |
| 10 | Enums and enum unions | done |
| 11 | Module aliases | done |
| 12 | Module types and ascription | done |
| 13 | Functors, with `mono`. The steps are in [functors.md](../design/functors.md). | functors can be declared and applied, also inside others, and a module type can declare one, also that of a parameter or one in what a functor makes |
| 14 | Generics | |
| 15 | Modules written inside a file, such as `module m { int x = 1; }` | done |

A construct that parses but is not implemented yet is an error that says so. What is missing from the steps that are done, and known bugs, are GitHub issues.

## The programs

| Program | What it does | What it starts |
|---|---|---|
| `clamc` | turns one module into C: `main.c`, and `main.functors.c` if it applies functors | `clang -E -v`, and only for a module that has to do with C headers |
| `clam` | finds the modules of a program, and has ninja run `clamc` and `clang` on each. It creates packages too. See [build.md](build.md). | ninja, git, and the program for `clam run` |
| `clam-lsp` | answers an editor's questions. See [lsp.md](lsp.md). | the same as `clamc` |
| `clam-fmt` | formats files. See [formatter.md](formatter.md). | nothing |
| `clam-scip` | writes an index of SCIP of the modules in a directory, for code browsers and review tools. See [semantic.md](semantic.md), "An index of SCIP". | the same as `clamc` |

### `clamc` runs `clang` to find the C headers

`clamc` never has `clang` compile anything. But a module with

```c
module c = #include "<stdlib.h>";
int f(int n) {
    return c::abs(n);
}
```

needs `stdlib.h`, and only the C compiler knows which directories it looks in. So `clamc` runs `clang -E -v` on an empty file (`C_compiler.header_directories`), or the same with what `CLAM_CC` names, reads the list of directories from what it prints, and gives that to libclang, which is a library in `clamc` and reads the header.

This happens at most once in a run. It happens with `-fsyntax-only` too, and also if only an interface that the module includes has C headers. For any other module `clang` is not started, as asking it takes longer than the rest of the compiler does.

### Flags have clang's names

`clamc` has clang's `-o`, `-fsyntax-only`, `-g`, `-I` and `-D`, the last two for C headers only. A new flag takes the name that clang has for the same thing, if it has one. The options for optimisation, such as `-O2`, are not decided.

## The compiler writes no interface files

Say `main.clm` includes `counter`. To compile it, the compiler parses `counter.clmi` from source and reads the types in it, and does the same for each interface that this one includes.

- With no `counter.clmi`, the interface is `counter.clm`. The whole file is parsed and its declarations are used, but the bodies of its functions are not checked.
- An interface is a plain value with no links to a syntax tree. The language server keeps what it made of each interface in memory, and does not parse it again while it and what it includes stay the same ([interface_artifacts.md](interface_artifacts.md)). Those artifacts can be written to files later.
- A module that applies a functor reads its body too, in the `.clm` if the `.clmi` only declares it. That will be so for generic functions.
