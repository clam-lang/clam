# Modules declared by their type in a `.clmi`

Status: implemented, except for a module that is a functor application or has a body in the `.clm`.

A `.clmi` can declare a module by its module type alone, as OCaml's `module M : S` does in an `.mli`. The `.clm` says which module it is:

```c
// shape.clm
type Point = struct { int x; int y; };
int count = 0;
int sum(Point* p) { count++; return p.x + p.y; }

// lib.clmi
module type Shape { type Point; int count; int sum(Point* p); }
module s : Shape;

// lib.clm
module shape = #include "shape";
module s : Shape = shape;

// main.clm
module lib = #include "lib";
int twice(lib::s::Point* p) { return lib::s::sum(p) + lib::s::sum(p); }
int* where = &lib::s::count;
```

## The problem

The C of `main` has to name the function and the variable that `lib::s::sum` and `lib::s::count` are. They are `shape`'s, and only `lib.clm` says so.

## The design

Only `mono` can look at the implementation of another module, as it has to for generic functions and functors. So it is `mono` that finds out what `s` is:

1. `main` is checked against `lib.clmi`. `s::Point` is abstract, and nothing in `lib.clm` changes how `main` is checked.
2. In Core, `main` uses `lib::s::sum`, `lib::s::count` and `lib::s::Point`.
3. `mono` looks up the binding of `s` in `lib.clm`: it is `shape`.
4. It puts `shape`'s in their place, as it does for `module s : Shape = shape;` in the module itself.

```c
// main's C, with names simplified
int* clam_main_where = &clam_shape_count;
clam_shape_sum(p)
```

So there is one `count` and one `sum`, each with one address, and a call costs what it did.

- The declarations of `lib.clm` are read and checked, with the interfaces that they need, but not the bodies of its functions. An error in these declarations, such as a `shape` that does not match `Shape`, is reported for `main` too, as `mono` then can't know what `s` is.
- If `s` is bound to a module that another `.clmi` declares by its type, that binding is looked up in turn. If this leads back to where it began, as when `a::s` is `b::t` and `b::t` is `a::s`, it is an error. Each `.clm` is right by itself there, so only `mono` can report it. A type can lead back to itself through two such files in the same way, as when `a::s::Q` is a `b::t::Q*`. These two are the only errors that `mono` reports here. If the `.clm` that defines `s` can see the whole circle, the error is there, at the definition.
- If `s` is bound to a functor application, `main` uses that application.
- If `s` has a body in `lib.clm`, its functions and variables are `lib`'s own, with names made from `lib` and the path, `s::sum`.

## What it costs

- A change to `lib.clm` runs `clamc` again on each module whose code needs the binding of `s`. `clang` runs only if their C is different.
- A library with such a module has to ship its `.clm` or a compiled form of it, as it has to for a functor or a generic function.

## Rejected

- **Reading only `lib.clmi`, with a wrapper in `lib` for each function.** It costs a call and gives `s::sum` a second address. A variable cannot be wrapped, so `Shape` could not have one unless `lib.clm` defined `s` with a body.
- **A pointer to each variable, defined in `lib`.** C does not accept its value as a constant in another file, so `where` above would not compile.
- **An alias made by the linker.** Linux and macOS do it differently, and the C that `clamc` writes would not link without special flags.
