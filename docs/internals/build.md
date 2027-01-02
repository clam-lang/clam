# Building a program

`clamc` compiles one module to C. `clam` builds a whole program: it finds the modules, writes down the steps of the build in a file, and has ninja run them. Ninja is a build tool like `make`, and runs only the steps whose inputs have changed.

```
clam build main.clm

  main.clm, counter.clm, counter.clmi
        |
        |  find the modules, by following each #include
        v
  target/main/build.ninja             written again by every build
        |
        |  ninja runs clamc and clang, for what has changed
        v
  target/main/main                    the program
```

| Command | What it does |
|---|---|
| `clam check` | reports the errors, and makes no executable |
| `clam build` | makes the executable |
| `clam run` | makes it and runs it |

`ninja` and `clang` have to be on the `PATH`. `clamc` is the one in the directory of `clam`, or else the one on the `PATH`.

## A program of two modules

`main.clm` includes `counter`, which has an interface of its own:

```c
// main.clm
module counter = #include "counter";

int main() {
    return counter::next(-1);
}
```

```c
// counter.clmi
int next(int n);
```

```c
// counter.clm
int next(int n) {
    return n + 1;
}
```

### 1. Find the modules

`clam` parses `main.clm`, finds the `#include`, and does the same for `counter.clmi` and `counter.clm`. It checks nothing here. The result is each module with the interfaces that it reads:

```
module     its code       interfaces that it reads
---------  -------------  ------------------------
main       main.clm       counter.clmi
counter    counter.clm    counter.clmi
```

This happens on every build, and the ninja file is written every time. So it always has the modules that the sources name now.

### 2. Write the steps

Each module is two steps: `clamc` makes C of it, and `clang` makes an object of the C. The last step links the objects.

```
main.clm ------+
               +--> clamc --> main.c ------> clang --> main.o ------+
counter.clmi --+    --root                                          |
               |                                                    |
               +--> clamc --> counter.c ---> clang --> counter.o ---+--> clang
counter.clm ---+                                                    |     |
                                                                    |     v
                    clamc --> runtime.c ---> clang --> runtime.o ---+    main
                    --runtime

                    clamc --> clam.h         each clang waits for this
                    --runtime-header
```

- The root module is compiled with `--root`, which adds C's `main`.
- `runtime.c` is the C that every program needs once.
- `clam.h` is the header that all of this C includes.

The real names are longer than in the picture, as in `main-3c4f3b90.c`. The number is made from the path of the `.clm`, since `a/list.clm` and `b/list.clm` can be in one program.

In the ninja file, with shorter names, the two steps of `main` are:

```
build main.c | main.warnings: clamc main.clm | counter.clmi clamc
  role = --root
  warnings = 'main.warnings'
build main.o: clang main.c || clam.h
```

A module that applies a functor has a third step, as in "The code of functors has a C file of its own" below.

Before the colon is what a step makes, and after it what it reads. `clamc` itself is an input, so a new compiler compiles everything again.

### 3. Run them

`clam build -v main.clm` shows each step. The first time, all of them run:

```
[1/8] clamc --runtime-header
[2/8] clamc --runtime
[3/8] clamc main.clm
[4/8] clamc counter.clm
[5/8] clang target/main/main-3c4f3b90.c
[6/8] clang target/main/counter-d5b62907.c
[7/8] clang target/main/runtime.c
[8/8] link target/main/main
```

After `return n + 1` is changed to `return n + 2` in `counter.clm`, three are left. `main` only depends on `counter.clmi`:

```
[1/3] clamc counter.clm
[2/3] clang target/main/counter-d5b62907.c
[3/3] link target/main/main
```

## What a change builds again

For the program above, this is what `-v` shows after each change:

| Change | `clamc` | `clang` | link |
|---|---|---|---|
| nothing | | | |
| the body of `next` | `counter` | `counter` | yes |
| a comment in `counter.clmi` | `counter`, `main` | | |
| a new function in `counter.clmi` and `counter.clm` | `counter`, `main` | `counter` | yes |
| a new struct in `counter.clmi` that `main` does not use | `counter`, `main` | | |
| the body of `next`, in a program with no `counter.clmi` | `counter`, `main` | `counter` | yes |
| a new `clamc` that makes the same C | all | | |

The sections below explain the rows.

### No module waits for another

To compile `main.clm`, `clamc` reads `counter.clmi` from source. It needs nothing that compiling `counter` makes, so ninja can run both at once.

### Without a `.clmi`, the `.clm` is the interface

A change to a body compiles only its own module if the module has a `.clmi`. If the `.clmi` has an abstract type, `type Total;`, or declares a module by its type, `module m : S;`, then `clamc` also runs again for what uses it, as only the `.clm` says what it is ([mono.md](mono.md)). `clang` runs if the C is another one: when `Total` goes from `int` to `long`, and not when a struct behind it gets a member. What `lib.clm` hides from `main` is not followed further than the type needs: if `Total` is a struct with a pointer to a type that `low.clm` hides, a change to `low.clm` does not run `clamc` for `main`. If the module has no `.clmi`, whatever includes it is checked again, as in the sixth row.

### C that comes out the same is not compiled again

`clamc` does not touch a C file that already has the right text. Its step has `restat`, which makes ninja look at the file again after the step. If the file has not changed, `clang` is not run.

This is why a comment in `counter.clmi` runs `clamc` twice and `clang` never.

### The code of functors has a C file of its own

```c
// coll.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    bool holds(Cell* c, elem::Key k) { return elem::compare(c.key, k) == 0; }
}
```

```c
// int_ord.clm
type Key = int;
int compare(int a, int b) { return a - b; }
```

```c
// main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::cell(int_ord);

int main() {
    a::Cell c = { 5 };
    return a::holds(&c, 5) ? 0 : 1;
}
```

There is no code for `cell` in the C of `coll`, as nothing is known of `Key` there. The code of `a::holds` is made when `main` is compiled, and `clamc` writes it to `main.functors.c`:

```
build main.c | main.warnings main.functors.c: clamc main.clm | ...
build main.o: clang main.c || clam.h
build main.functors.o: clang main.functors.c || clam.h
```

The C has the lines of `coll.clm` in it, for failed checks and for the debugger. So a new comment at the top of `coll.clm` changes that file, but not `main.c`:

| Change | `clamc` | `clang` | link |
|---|---|---|---|
| a comment at the top of `coll.clm` | `coll`, `main` | `main.functors.c` | yes |
| the body of `holds` | `coll`, `main` | `main.functors.c` | yes |
| the body of `compare` | `int_ord`, `main` | `int_ord` | yes |

- The ninja file is written before anything is compiled, and has to list `main.functors.c`. `clam` parses each `.clm` for its includes in any case, and sees there whether it has a `module a = f(b);` (`Modules.is_application`).
- There is one such file for a module, with all its applications. A file for each would need to know those inside the bodies of functors, which can be in other modules.
- `coll.clm` is in the depfile of `main`, also if `coll.clmi` declares `cell`. A module that includes `coll` and applies nothing depends only on `coll.clmi`.

### The files that were read are listed by the compilers

A module can read more than the ninja file says: C headers, and the interfaces that its interfaces include. So each step writes the files that it read to a "depfile". Ninja keeps the list for the next build.

- `--project-root` is what the names in the C are made from: the root of the package, or the directory of the file in `clam run main.clm`. It is on the command line of each `clamc`, so another root compiles every module again. If it was the working directory, two builds from two directories into one `--build-dir` would have different names for one function.
- `clamc --depfile` lists every file that it read, C headers too. A change to one compiles the module again.
- `clang` lists the headers that the C includes. This is needed as well. If the body of a `static inline` function in a header changes, `clamc` makes the same C, but `clang` still has to run.

### A new `.clmi` is noticed, unless it is old

The interfaces that a module includes itself are also inputs in the ninja file, though the depfile has them too. The depfile is from the last build. It cannot know of a `counter.clmi` that did not exist then.

Ninja goes by the time of a file. **Trap:** a new `.clmi` that is older than the last build is not noticed, as after a `mv` of an old file.

### `clam.h` comes from the compiler

`clam.h` and `runtime.c` are files in `lib/c_backend`. Dune puts their texts in `clamc` as strings, so they always agree with the compiler, and there is nothing to install. The build writes them beside the C of the modules.

Each `clang` waits for `clam.h`, which is what `|| clam.h` says. That only gives the order for the first build. After it, `clam.h` is in the depfile of each `clang`.

It is written only if the text is new, so another `clamc` with the same text causes no `clang`.

### `clang` makes a debug build

| Flag | Why |
|---|---|
| `-g` | for a debugger |
| `-gno-column-info` | `#line` in the C gives the lines of the module, but no columns, so a column would be that of the C |
| `-O0` | some compilers optimize if nothing is said, as that of nix does |

What the environment's `CFLAGS` has comes after these, and in the rule that links too, as `-fsanitize=address` must be in both (`Build_plan.c_flags_of_environment`). It is written into the ninja file, so a change to it compiles everything again.

### `CLAM_CC` is a part of the commands

`clang` in the ninja file is the program that `CLAM_CC` names, if it is set (`C_compiler`). `clam` reads it once, and writes it into the rules:

```
rule clamc
  command = CLAM_CC='/opt/llvm/bin/clang' '/usr/bin/clamc' -g ...
rule clang
  command = '/opt/llvm/bin/clang' -g ...
```

- `clamc` has it as it asks the C compiler for the directories of headers. Ninja runs a step again if its command is another one, so a change of `CLAM_CC` runs `clamc` again too, and not only `clang`.
- A relative path is made absolute first. A package is built in the root of its project, where the path would be another one.
- **Trap:** a new version of the same program is not noticed, as its name is the same.

## Errors and warnings

### Every module's errors are reported, once

Ninja is run with `-k 0`, so it goes on after an error. Say both modules have one:

```c
// main.clm
module counter = #include "counter";

int main() {
    return counter::next("one");
}
```

```c
// counter.clm
int next(int n) {
    return "one";
}
```

One build reports both:

```
error: mismatched types
    ┌─ counter.clm:3:12
  3 │      return "one";
    │             ^^^^^ expected `int`, found `const char[]`
error: mismatched types
    ┌─ main.clm:5:26
  5 │      return counter::next("one");
    │                           ^^^^^ expected `int`, found `const char[]`
```

An included module is a step of its own. With `--own-errors FILE`, each step reports only the errors of its own module, so none is printed twice. An error that only this module has must then be in its own file. A cycle of includes is reported by each module that comes back to itself through what it includes.

A step can also be stopped by an error in another file which the step of that file does not find. No error may be lost, so `clam` prints that one at the end:

1. A step that fails writes a file, `main.errors` for `main.clm`. If it printed errors, the file says which. If it printed none, the file has the errors in other files, with their texts (`Errors_file`).
2. When ninja is done, `clam` reads these files. It prints each error in another file that no step has printed, once.

Most often there is nothing to print: if `lib.clm` has an error, then each module that includes it fails too, and the step of `lib.clm` has printed it. Two steps have the same error if its file, place and message are the same. The notes are not compared, as a cycle of includes starts at another module in each step.

If a step fails and there is still nothing to show, `clam` says that this is a bug (`print_errors_in_other_files`).

Ninja prints lines of its own about a step that failed, such as the whole command. `clam` leaves them out, except with `-v`.

### Every build prints all the warnings

A module that is not compiled again would say nothing, and its warnings would be forgotten. So they are kept in a file:

1. `clamc --warnings` writes a module's warnings to a file beside its C. The file is an output of the step.
2. When ninja is done, `clam` prints the files of all the modules.

The same warning can be in the files of two modules, if it is about the C of a functor that both apply. The file keeps the warnings apart (`Warnings_file`), and `clam` prints one that it has printed already only once.

A module with an error has no such file. Its step prints the warnings with the errors.

### `clam check` runs only `clamc`

It writes the same ninja file and asks for the target `modules.checked`, a name that stands for the C of every module. So `clang` never compiles anything, and a build after it has only the C left to compile.

It finds what `clamc -fsyntax-only` finds, and three things more:

- what clang says about the C (`lib/c_warnings`)
- a `main` that is missing or has the wrong type
- a `.clm` that is missing for a type that its `.clmi` hides

### Two builds do not mix

A lock on the build directory keeps two builds from running in it at once. The second one waits.

## Running the program

`clam run` exits as the program does. If a signal stops the program, the status is 128 and the signal's number: 134 for a check that failed.

```c
// main.clm
int main() {
    int[2] a = { 1, 2 };
    int i = 2;
    return a[i];
}
```

```
main.clm:5:13: check failed: index out of bounds
```

What follows `--` on the command line is given to the program. `clam` takes it off before cmdliner, the library that reads the options, sees the rest. Cmdliner would take the first of it for the FILE.

## Packages

Without a file, `clam check`, `clam build` and `clam run` take a package. A package is a directory with its root module in `src/main.clm`. A `clam.toml` there gives it a name. A workspace is several packages that are kept together, and its `clam.toml` lists them:

```
ws/
  clam.toml              [workspace]
                         members = ["geometry", "tools/plot"]
  geometry/
    clam.toml            [package]
                         name = "geometry"
    src/main.clm
  tools/plot/
    src/main.clm         no clam.toml: its name is that of its directory
```

### The nearest `clam.toml` decides, unless a workspace has it as a member

`clam` looks for a `clam.toml` in the working directory, and then in each one above it. From `ws/geometry/src`:

```
ws/geometry/src     no clam.toml
ws/geometry         a package. Is it in a workspace? Look further up.
ws                  a workspace, and `geometry` is one of its members
```

So the project is `ws`, and `geometry` is the package that is built. In `ws` itself, all of them are. `-p` chooses one by its name.

- A package that the first workspace above it does not list is a project of its own.
- If one member is inside another, the working directory is in the innermost one that contains it.

### A mistake in one member is an error for all

The manifests of all members are read, also to build only one. Two members with the same name would share a directory in `target`, and that is found only by reading them all.

A member without a `clam.toml` must have a `src/main.clm`. So a member that is misspelt is an error.

### A package is built in the root of its project

The root is the directory of the workspace, or of a package that is in none. The build runs there, whichever directory the command was given in, so the paths in the ninja file and in errors are always the same.

- The build's files are in `target/NAME`, as for a file of that name.
- The paths in the command's options, such as `-I`, are from where the command was given. They are made absolute first.
- The program also runs in the directory where the command was given, not in the root.

Several packages are built one after another, each with its own ninja file. An error in one does not stop the next.

### A key in `clam.toml` that is not known is an error

`Manifest` reads the file into records that have its shape, with `Decode`, which makes the reader of a table from its keys. A new key is a field of a record and a line in its reader.

The TOML itself is parsed by `otoml`. It keeps no positions, so only an error in the syntax has a line.

### `clam new` and `clam init` make what is missing

Both write what is missing of `src/main.clm`, a git repository, `target/` in `.gitignore`, and `clam.toml`. For `clam new` the directory must not exist. That is the only difference.

- If there is a `clam.toml` already, `clam init` is an error.
- There is no new repository inside another one, or if git is not installed.
- `clam.toml` is written last, so that `clam init` can be run again after a failure.

## C headers are read once for each module

A step reads the C headers that its module names, and those that the interfaces it includes name. If several modules include the same headers, each reads them, and so does `clang` for each. It is the same in C.

## A path is not a string

A path is a `Path.t` (`lib/fs`) from the command line on. It is made with `Path.of_string` where it comes in, and `Fs` reaches the filesystem. The compiler does the same, down to the headers that clang names.

It becomes a string only for what takes one: a command, clang, or a message.

## Where to look

1. `lib/build_plan/build_plan.mli`, which writes the ninja file.
2. `Driver.modules_of_program` in `lib/driver/driver.mli`, which finds the modules.
3. `bin/clam/main.ml`: `build` does all of the above in order, and `run_ninja` runs ninja and prints what a user needs of its lines.
4. `lib/process/process.mli`, which runs ninja, git and the program of `clam run`.
5. `bin/clamc/main.ml`, for how a step writes its C, its depfile and its warnings.
6. `bin/clam/project.mli` for packages, `lib/manifest/manifest.mli` for `clam.toml`, and `bin/clam/scaffold.mli` for `clam new` and `clam init`.
