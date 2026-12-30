# Compiling functors

Status: steps 1 to 3 are done, and a part of step 4.

What a functor means is in [DESIGN.md](../../DESIGN.md), "Functors". This is how to compile one, and in which steps to build it.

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

int main() {
    a::Cell x = { 5 };
    return a::holds(&x, 5) - 1;
}
```

## The body is checked once, where it is written

`cell` is checked when `coll.clm` is compiled, also if nothing applies it. In the body, `elem` is a module that has the module type `Ord`, and nothing else is known of it. `module s : Ord = int_ord;` makes such a module already, with symbols of its own.

There is one difference. The size of `elem::Key` will be known when the code is made, so a value of the type is allowed. An abstract type can otherwise only be behind a pointer.

There is no C for `cell` itself, as nothing is known of `Key` yet.

## An application is checked without the body

To check `main`, the compiler needs to know what `cell` declares, and not how `holds` works. That is in the interface of `coll`, as for any function.

1. `int_ord` is compared with `Ord`, as in `module s : Ord = int_ord;`. Its `Key` must also be complete, with nothing `const` by value.
2. `a` gets an instance of what `cell` declares, with `int` for `elem::Key`. So `a::holds` takes an `a::Cell*` and an `int`.

## `Mono` makes the code

The Core of `main` calls `a::holds`, and nothing defines that yet. `Mono` may look at the implementation of another module, so it gets the Core of the body of `cell` and replaces the names in it:

| In the body | In `main` |
|---|---|
| `elem::Key` | `int` |
| `elem::compare` | `int_ord::compare` |
| `Cell` | `a::Cell` |
| `checks`, `holds` | `a::checks`, `a::holds` |

`Core_map` does such a replacement already, for ascribed modules. If another module uses `main`'s `a`, it calls the `holds` that was made for `main`.

## The code of the instances has a C file of its own

`clamc` makes two C files for `main`:

| File | What is in it |
|---|---|
| `main.c` | what is written in `main.clm`: `main` |
| `main.functors.c` | what is made for all the applications in `main.clm`: `a::checks` and `a::holds` |

They are apart because of what has to be compiled again. The C has the lines of the source in it, for failed checks and for `#line`:

```c
// main.functors.c, a sketch
#line 9 "coll.clm"
bool main_a_holds(Cell* c, int k)       // a comment at the top of coll.clm makes this line 10
```

So a new comment in `coll.clm` changes the C of `holds`. In `main.c`, it would have `cc` compile all of `main` again, and every other module that applies `cell`. Now `cc` compiles only `main.functors.c`. `clamc` runs again for `main` in any case, as it reads the body of `cell`, but it writes the same `main.c`, and the build stops there.

- There is one such file for a module, and not one for each application. `clam` lists all files for ninja before anything is compiled. It parses each module for its includes, so it sees whether `main.clm` has an application, and lists `main.functors.c` if so. It does not see those that the body of a functor adds, which can be in another file.
- `coll.c` has nothing for `cell`. Two modules that apply `cell` to `int_ord` each have their own code, as each application has its own variables and functions.

## Types and functions need different ids

If `other.clm` has `module b = coll::cell(int_ord);`, then `b::Cell` is `a::Cell`, and `b::holds` is not `a::holds`. So they can't be told apart in the same way:

| | The same if they have the same |
|---|---|
| a struct or an enum | place in `cell`, functor and arguments |
| an abstract type, if `cell` has a module type | name, functor and arguments |
| a function or a variable | application, as `a` in `main.clm` |

So a type keeps the id that it has in `cell`, and gets the functor with its arguments beside it (`Symbol.Application`). A function or a variable gets a new id in `main`. An argument is the same if it is the same module: a file, or what one declaration made. Its types are not compared.

## A failed check has to name the file of the functor

`checks++` stops the program if it overflows, and says where. The C has one name of a file for this (`clam_file`). `main.functors.c` can have code from several: `coll.clm`, and that of any other functor that `main` applies. The same goes for `#line`, which a debugger uses, and for the `Source_map`, which finds the place in the module for a warning about the C.

All the code of a function is from one file, and so is the value of a variable, as that of `checks`. So each function and each variable in Core gets its file, and a position in it stays a line and a column.

A warning about the body of `cell` would be in `main.warnings` once for each application. It is about `coll.clm`, and has to be shown once.

## The C headers of a functor are included in the second file

If `cell` calls `stdio::printf`, the C of `a::holds` needs `<stdio.h>`. So `main.functors.c` includes the headers of all functors that `main` applies, and `main.c` those that `main` uses itself.

- Each C file has its own copy of what a header defines as `static` (`DESIGN.md`, "Importing C headers"). So the instances in `main` share one, and it is another than that of `main.c`.
- Two functors can use headers that cannot be in one C file. Each is fine by itself, and `main` names neither header. The error then has to say which two applications bring them.

## What else has two C files now

- `DESIGN.md` says that `clamc` turns a module into one C file, and that a module has two steps. Both change with this.
- The ninja rule for `clamc` names one output, and its depfile after that.
- `clamc main.clm -o main.c` writes `main.functors.c` beside it. With no `-o`, both are printed, each after its name.
- `coll.clm` is an input of `main`, also if `coll` has a `.clmi`, as `main` has the code of its functors.

## What it costs

- The body is compiled again for each application, also for two with the same argument. An application in a body is one more for each application around it.
- A change to the body of `cell` has `clamc` run again for `main`, also if `coll` has a `.clmi`. `cc` compiles `main.functors.c` again, and not `main.c`.
- A module that applies a functor has one more C file to compile.
- A library with a functor has to ship its source.

## The steps

Each is a review that works on its own.

1. **Check the body.** A functor can be declared, and mistakes in its body are reported.
2. **Apply a functor**, in the same file or another, with the ids above and the second C file.
3. **A module type for what it makes**, `module cell(elem : Ord) : CellOf<Key = elem::Key> { ... }`, and a functor that a `.clmi` declares.
4. **Functors inside others.** A body can apply another functor, but not its own, also not through another one. A module type can ask for a functor. With this comes `module max = impl::max;` as the definition of a functor in the `.clmi`: its body applies `impl::max` to the parameters. Done: the applications in a body, and the functors that are declared in one.

An argument is a module from a file or an application, until modules can be written inside a file.

## Rejected

- **Checking the body for each application, as a C++ template.** A mistake in the body would be reported to whoever applies it first.
- **One compiled body for all applications**, with the operations passed as pointers. An `elem::Key` could then not be held by value, and each `compare` would be a call through a pointer.
- **The instances in `main.c`.** It needs no second file, but each line that moves in `coll.clm` compiles all of `main` again.
- **A table in `coll.c` with the line of each check**, where `main.c` only has the number of the check. The lines of `#line` would still be in `main.c`. Without them a debugger can't show the body of a functor, and every build of `clam` is one for a debugger.
- **A C file for each application.** A change would compile less, but the build would have to read every module, and the bodies of the functors, to know its own files.
- **Code in `coll`, for each application in the program.** `coll` would have to be compiled again whenever someone applies `cell` to something new, and could not be compiled on its own.
