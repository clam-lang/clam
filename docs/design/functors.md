# Compiling functors

Status: step 1 is done.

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

`Core_map` does such a replacement already, for ascribed modules. `a::checks` and `a::holds` are then defined in the C of `main`, the file with the application. If another module uses `main`'s `a`, it calls these.

## Types and functions need different ids

If `other.clm` has `module b = coll::cell(int_ord);`, then `b::Cell` is `a::Cell`, and `b::holds` is not `a::holds`. So they can't be told apart in the same way:

| | The same if they have the same |
|---|---|
| a struct or an enum | place in `cell`, functor and arguments |
| an abstract type, if `cell` has a module type | name, functor and arguments |
| a function or a variable | application, as `a` in `main.clm` |

The id of an instance (`Instance_id`) is now a file and a number, which counts what is declared there. It has to be able to be a functor with its arguments too. An argument is the same if it is the same module: a file, or what one declaration made. Its types are not compared.

## A failed check has to name the file of the functor

`checks++` stops the program if it overflows, and says where. The C has one name of a file for this (`clam_file`), and that would be `main.clm` for code from `coll.clm`. The same goes for `#line`, which a debugger and the warnings of the C compiler use. So a position in Core needs its file.

## What it costs

- The body is compiled again for each application, also for two with the same argument.
- A change to the body of `cell` compiles `main` again, also if `coll` has a `.clmi`.
- A library with a functor has to ship its source.

## The steps

Each is a review that works on its own.

1. **Check the body.** A functor can be declared, and mistakes in its body are reported. An application is still "not implemented".
2. **Give a position in Core its file.** Nothing changes for a user.
3. **Apply a functor**, in the same file or another, with the ids above.
4. **A module type for what it makes**, `module cell(elem : Ord) : CellOf<Key = elem::Key> { ... }`, and a functor that a `.clmi` declares.
5. **Functors inside others.** A body can apply another functor, but not its own, also not through another one. A module type can ask for a functor.

An argument is a module from a file or an application, until modules can be written inside a file.

## Rejected

- **Checking the body for each application, as a C++ template.** A mistake in the body would be reported to whoever applies it first.
- **One compiled body for all applications**, with the operations passed as pointers. An `elem::Key` could then not be held by value, and each `compare` would be a call through a pointer.
- **Code in `coll`, for each application in the program.** `coll` would have to be compiled again whenever someone applies `cell` to something new, and could not be compiled on its own.
