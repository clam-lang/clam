# Performance

`clamc` takes about 1.5 s for SQLite, one module of 108,000 lines.

## Accidentally quadratic code

The cost for one item must not grow with the number of items. Avoid it while writing, when it costs nothing:

| Antipattern | Instead |
| --- | --- |
| Searching a list for each item | Build a `Map` or a `Set` once |
| `Map.cardinal` in a loop | A counter in the fold |
| Counting or indexing a list (`List.length` and `List.nth` do not compile) | An `iarray`, made once where the items are known |
| `xs @ [ x ]` in a loop | `x :: xs`, and `List.rev` after the loop |
| Making a list, a set or a scope again for each item | Add the item to the one there is, or make it once for all of them |
| Scanning a whole table for each item | Go through the table once and collect a `Set` |
| Going through the whole file for each diagnostic | Find the line starts once (`Source.Lines`) |
| Combining two large sets that are mostly the same one | Compare with `==` first (`join` in `lib/check/flow.ml`) |
| Going through all types that are known for each file (`Interface.t` of everything that was read) | Look up what the file uses (`progress_of` in `lib/interface/interface.ml`) |
| Joining for each file the types of all that it reaches, from those of each module that it includes | One table of all that was read, where a file finds what it reaches by its symbols (`Known_types` in the driver) |
| Going through all that a type leads to, for each declaration that has it | Keep one set of the structs that were seen, for the whole file (`Passed_to_c.check`) |
| Going through all that a value has in it, for each place that uses it | Keep the answer for each struct (`Value_facts`, `Layout.of_type`) |
| Giving each function all the structs that it leads to | One table for the file, which is asked for what is needed (`Core_eval.bodies`) |
| Doing the same slow work for each module that asks | Remember the result by its inputs (`C_headers.import`) |

To check, generate a program with 2000, 4000 and 8000 of the thing and time each of these on it. The time should double.

```
clamc main.clm > /dev/null
clamc --emit-core main.clm > /dev/null
```

The first does not print Core, and the second makes no C.

## Which step takes the time

Every build of `clamc` and `clam` can write a timeline of its steps, such as `read headers`, `check functions` and `mono`:

```
CLAM_TRACE=spans clam run main.clm
```

Each process writes a file in the directory `spans`, as `clam run` starts a `clamc` for each module. Open one in [Perfetto](https://ui.perfetto.dev). A step is marked with `Trace_core.with_span`, and [Trace_file](../lib/trace_file/trace_file.mli) writes the file.

## Benchmarks

`bench/` measures time and allocation with [bechamel](https://github.com/mirage/bechamel):

```
nix develop -c dune exec --root . bench/bench.exe
nix develop -c dune exec --root . bench/bench.exe -- --only scaling/modules
nix develop -c dune exec --root . bench/bench.exe -- --json results.json
```

- `stages` takes one program with something of everything through the parser, the names, the check, Core, the text of Core and C. Each stage does the work of those before it too, except that the one for C leaves out the text of Core.
- `scaling` compiles three sizes of one construct, each twice the one before.
- `recheck` checks `main.clm` again after an edit to one literal in it, as the language server does, and measures only that check. One program includes many interfaces of 100 declarations each, and the other has many functions.

Compare allocations first: they are nearly the same in every run, and times are not. But they miss slow work that allocates nothing, such as searching a list, and all that libclang does.

Compare only runs with the same `--only` and the same `TMPDIR`. What ran before in the process can change a time by 20% or more, and longer paths allocate a little more.

`bench/against_base.sh origin/main` compares a branch with the commit that it starts from. CI compares each pull request with its base and leaves the report as a comment. It points out what allocates over 5% more or takes over 20% longer, and a slowdown never fails.

Each push to `main` starts a run in [clam-lang/perf](https://github.com/clam-lang/perf), which keeps the history as CSV files. Its README has queries for them. The runners are not all equally fast, so each run measures the commit of the run before it too. Compare the two of one run, and not the times of two runs.

A new construct goes into `bench/programs.ml`. `dune runtest` compiles each program once, to see that it still compiles, and measures nothing.

## When not to fix it

Simple code comes first. A fix that adds a data structure, a cache or a second form of a function has to save time that someone would notice, on a program that someone would write. Measure that too, not only 8000 of one thing: a struct of 100 members, a sum of 20 terms, 200 errors, SQLite.

Some steps are quadratic and are left so for this reason:

- finding a member of a struct
- evaluating the operands of a long chain of operators in `Failures`
- the span of each operator in a long chain, as `Cst.Node.span` goes down to the first token of `a + b + c` for each `+`. A sum of 2000 calls takes about 0.2 s, and one of 8000 about 2 s
- a diagnostic with a related span far away, as Grace reads all the lines between
- a C struct with many structs with no tag in it
- taking a module's own types and structs out of those of all modules (`is_own` in `Interface.read`), which is about 0.2 s for 4000 modules
- reading the `.clm` of a module that has a `.clmi`, and checking the functors of another module for their Core, which join the types of all modules and imports that the file reaches (`Known_types.reached` in the driver). That is once for the module that is compiled, once for each module whose `.clmi` declares a module or a functor by its module type and is used, and once for each module whose functors are applied. It is quadratic only if each of those reaches most of the program
- a C struct that one import names with no body and another defines: each module keeps whether it reaches an import that gives the body, for each such struct that the imports it reaches name (`Known_types.without_body_in`). It is quadratic only if many modules each reach many such structs
- a use of a struct that is nested thousands deep: clang goes through all of it for each `{}` and each assignment in the C. With 4000 structs in each other and 4000 functions that each have a `*a = {};`, clang takes 2.9 s of the 3.2 s
- a function of a C header that two imports give a `restrict` on different parameters: each file looks at each of its imports and includes for each such function, and each module keeps what it reaches of one when it is first asked (`Known_types.value_in_reach`). It is quadratic only if many files each have many imports or includes, and there are many such functions
- a loop in a loop in a loop: what is assigned to in a loop is looked for in all of its body, for each one (`Uses.assigned`), which is about 2 s for a `for` with 4000 others inside one another. More than about 1000 are an error in the end, as clang does not read the C
- what is nested deeply in `Lower`: a loop, an `if` or a block looks in all that is in it for a `break` of its own, and each `if` moves the variables declared in it to the front of the one around it. That is about 0.3 s for 4000 levels
- the indentation of the C: each level has four more spaces, so the C of a chain of 2000 `? :` has 77 MB. `clamc` took 7.7 s and 9.2 s for it in two runs, of which about 1 s is its own work and the rest is in the system or waiting

## Functors that apply others

Each application has code of its own, so a functor that applies the one before it twice doubles the code:

```c
module type Any { type Key; }

module f0(e : Any) {
    int count = 0;

    int bump() { return ++count; }
}

module f1(e : Any) {
    module a = f0(e);
    module b = f0(e);

    int bump() { return a::bump() + b::bump(); }
}
```

With an `f2` that applies `f1` twice, and so on, one application of the last functor makes this much. In the last two columns, each functor also has a `type T = a::T;`, which leads through all of them to a struct in `f0`. The numbers are what the compiler allocates, as `OCAMLRUNPARAM=v=0x400` prints it. They are the same in each run, and times are not:

| Levels | Applications made | `clamc` | `clamc`, with the type | `ocamlc`, with the type |
| --- | --- | --- | --- | --- |
| 10 | 2,047 | 0.5 GB | 0.7 GB | 0.6 GB |
| 12 | 8,191 | 2.1 GB | 2.9 GB | 2.5 GB |
| 14 | 32,767 | 9 GB | 12 GB | 11 GB |

So it grows as the applications do. The largest of these takes a few seconds, with either compiler.

A name such as `a::b::a::bump` is looked up in the body of each functor on the way, and all the longer names ask for the same steps again. So `Lookup` has a value for each module that is made (`made_module`), and keeps in it what it finds for each name.

In a chain, each functor applies the one before it once. If it has such a type, 100 levels allocate 0.3 GB, 200 allocate 1.1 GB and 400 allocate 6.1 GB, and the last take 3.2 s. It costs more if each functor also passes on a parameter that has a functor in it, and applies that (`scaling/functors-passed-on`):

```c
module type Any { type Key; }

module type Made { type Cell; }

module type Makes { module make(elem : Any) : Made; }

module pass0(m : Makes, elem : Any) {
    module made = m::make(elem);
}

module pass1(m : Makes, elem : Any) {
    module below = pass0(m, elem);
    module made = m::make(elem);
}
```

| Levels | Allocated | Heap | Time |
| --- | --- | --- | --- |
| 100 | 0.7 GB | 0.1 GB | 0.2 s |
| 200 | 2.8 GB | 0.4 GB | 1.0 s |
| 400 | 13.3 GB | 2.9 GB | 6.2 s |

The `m::make` of `pass0` is that of `pass1`, and so on up to the module that is given to the last functor. Each type that `m::make` makes needs the answer in each functor on the way, so `Nested_applications` looks for it once in each (`functors_given_in`). Without that, 200 levels allocate 28 GB.

The rest is the same in both chains. The last functor has a module in it for each level, `a::a::a`, and so has each one before it, which is 80,000 modules for 400 levels. Each has its whole path, as a list of names and as an `Instance_id`, so the memory grows with the cube of the levels. The list of the modules in a functor is also copied for each level around them. No program that someone writes is that deep, so the paths are not shared.

An argument can have the application around it in it, and so can the one beside it (`scaling/nested-arguments`):

```c
module type Any {
    type Key;
}

module copy(e : Any) {
    type Key = e::Key;
}

module made0(e : Any, o : Any) {
    type Set = struct {
        e::Key k;
        o::Key l;
    };
}

module made1(e : Any, o : Any) {
    module down = copy(e);         // has the application of `made1` in it
    module below = made0(down, e); // `e` is the `down` of the functor around, and has that one in it
}
```

With a `made2` that applies `made1` in the same way, and so on, each argument is as long as the two before it together, if it is written out. 26 levels allocated 4.1 GB, and 28 needed more memory than that.

So an application is never walked as if it was written out. `Symbol.Application.make` makes them all, and gives each a digest that is made from those of the applications in it. Two are compared by it, what goes through one remembers what it has found for each digest (`remembering`), and a message writes the outer three levels.

| Levels | Time |
| --- | --- |
| 20 | 0.03 s |
| 40 | 0.07 s |
| 80 | 0.3 s |
| 160 | 2.3 s |

An argument that an application makes is known by that application. So modules that are given to each other have each other in them too, by whatever name:

```c
module type Any {
    type Key;
}

module pair(a : Any, b : Any) {
    type Key = a::Key;
}

module ints {
    type Key = int;
}

module m0 = pair(ints, ints);
module m1 = pair(m0, m0); // `m0` is twice in it
module m2 = pair(m1, m1); // and here it is four times
```

With 800 of these a file takes 0.07 s. In the body of a functor, an application of that functor puts its arguments in each of them. One that did so for each `m` alone went through all before it again: 800 took 10 s. Now they share what was found (`made_inside` in `Module_contents.becomes` and in `Nested_applications`), and it is 0.4 s.

Each use of a type asks what the modules in it really are, as after `module s = ints;`. `Defined_modules` and `Mono` keep the answers too. A file with 400 functions that use a type 400 deep took 4.3 s without that, and takes 0.05 s.

OCaml's own `compare` and `=` know nothing of this, and would go through all of it. A type, a symbol, an import and a list of them all can have an application in them, and a test with small programs would not show the mistake. So an application has a field that makes both raise `Invalid_argument "compare: abstract value"` ([Incomparable](../lib/incomparable/incomparable.mli)). Compare with the function of the type:

| What | Compared with |
| --- | --- |
| `Symbol.t`, `Body_id.t`, `Application.t` | `equal` and `compare` of its module |
| `Ty.t`, `Ty.slot`, `Ty.signature` | `Ty.agrees`, `Ty.equal_slots`, `Ty.equal_signatures` |
| `Core.ty`, `Core.slot`, `Core.signature` | `Core_type.equal`, `compare_slots`, `equal_signatures` |
| `Core.global`, `Core.import` | `Core_type.equal_globals`, `equal_imports`, `compare_imports` |

Several applications beside each other cost the same each: 4,000 in one body, each with a type, take 0.4 s.
