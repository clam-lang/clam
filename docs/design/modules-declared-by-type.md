# Modules declared by their type in a `.clmi`

Status: proposed, not implemented.

A `.clmi` can declare a module by its module type alone, as OCaml's `module M : S` does in an `.mli`. The `.clm` says which module it is:

```c
// shape.clm
type Point = struct { int x; int y; };
int sum(Point p) { return p.x + p.y; }

// lib.clmi
module type Shape {
    type Point = struct { int x; int y; };
    int sum(Point p);
}
module s : Shape;

// lib.clm
module shape = #include "shape";
module s : Shape = shape;

// main.clm
module lib = #include "lib";
int three() { return lib::s::sum({ 1, 2 }); }
```

## The problem

`main` is compiled from `lib.clmi` and never reads `lib.clm`, so it cannot know that `lib::s::sum` is `shape`'s `sum`. The C of `main` needs a name to call that depends only on `lib.clmi`.

This does not arise when the `.clmi` itself has `module s : Shape = shape;`. `main` then knows what `s` is and calls `shape`'s function directly.

## Functions

`lib` defines a wrapper for each function of `s`, with a name made from `lib` and the path `s::sum` (names are simplified here):

```c
// lib's C
int clam_lib_s_sum(struct clam_shape_Point p) { return clam_shape_sum(p); }

// main's C
extern int clam_lib_s_sum(struct clam_lib_s_Point);
```

- A wrapper costs a call, unless link-time optimisation removes it.
- `s::sum` is the wrapper in `lib.clm` too, so it has the same address in `lib` and in `main`. Its address differs from that of `shape::sum`.
- The name has to tell the parts of the path apart: `a_b::c` and `a::b_c` are two functions.
- A function of C's, or one from a header, is wrapped in the same way.

## Types

Nothing is converted. The two C files have different names for one struct, with the same members in the same order. An abstract type is an incomplete struct in `main`, as one of a `.clmi` is today. The C is compiled with `-fno-strict-aliasing`.

## Variables

A variable cannot be wrapped: a `count` in `lib` would be a copy of the one in `shape`. So there is a rule:

> If a `.clmi` declares `module s : S;` and `S` has a variable, the `.clm` must define `s` with a body. It cannot bind `s` to another module or to a functor application.

If `Shape` also has `int count;`:

```c
// lib.clm
module s : Shape { int count = 0; ... }   // valid: `count` is lib's own, and is named directly
module s : Shape = shape;                 // error: `count` is shape's
```

The error suggests writing `module s : Shape = shape;` in the `.clmi`. What `Shape` leaves abstract is still abstract to `main`, which only learns that `s` is made from `shape`.

The rule also counts the variables of a module that `S` declares by its type.

Modules with a body inside a file are the last step in `docs/internals/architecture.md`. Until then, a module type with a variable needs the binding in the `.clmi`.

## Rejected

- **A pointer to the variable**, `int* const clam_lib_s_count = &clam_shape_count;`, with `*clam_lib_s_count` in `main`. C does not accept its value as a constant in another file, so `int* p = &lib::s::count;` at module level would not compile. A module that declares `lib::s` again under its own name would need the same constant.
- **An alias made by the linker.** Linux and macOS do it differently, and the C that `clamc` writes would not link without special flags.
- **Letting `main` read `lib.clm`.** It breaks the rule that a module is compiled from interfaces only, and a change of `shape` to another module would recompile everything that uses `lib`.
- **No variables in `module s : S;` at all.** It also rejects a module with a body, which has no problem.
