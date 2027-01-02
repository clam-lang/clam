# Attributes

`[[nodiscard]]`, `[[deprecated("text")]]` and the others of C23 can be written in many places, and each phase reads only some of those. So two things are kept apart:

- **What is wrong with an attribute** is found by `Attributes.check`, in one walk through the tree of a file.
- **What an attribute says** is asked by the phase that does something with it. It reports nothing.

This is a file with one mistake of each kind:

```c
[[nodiscrad]] int a = 1;              // cannot find attribute `nodiscrad`
[[noreturn]] int b = 2;               // misplaced `noreturn` attribute
[[maybe_unused("x")]] int c = 3;      // `maybe_unused` takes no arguments
[[maybe_unused, __maybe_unused__]]    // a warning: duplicate `maybe_unused` attribute
int d = 4;
```

## The place of an attribute is the node that it is in

The parser takes attributes wherever C23 has them and does not ask which they are. They are the `AttrSpec`s of a node:

```
[[noreturn]] int b = 2;

VarDecl
  AttrSpec
    Attr 'noreturn'
  Type
  Variable 'b'
```

The kind of the node says what the attributes are on, here a variable, and with that `check` knows whether they can be there. Two kinds need a second look:

- A `TypeDef` is another name for a type, or a type of its own: `nodiscard` is only for the second. What comes after the `=` says which.
- The `AttrSpec`s of a `ParamList` or a `FnSuffix` come after the `)`, as in `int f(int n) [[unsequenced]];`. They are about the type of the function.

Attributes after a name, as in `int x [[deprecated]] = 1;`, or after `struct`, are an error of the parser. They are in an `ErrorTree`, where `check` says nothing more about them.

## Nothing is left out in silence

If each phase reported what is wrong in the places that it reads, an attribute in a place that no phase reads would do nothing, and no one would say so. That is why there is one walk, over every node. A place that is added to the grammar later has the attributes checked without a change to any phase.

The price is a second walk through the tree, which costs as much as its size.

## The errors do not stop `constexpr`

An error in a name or a type stops the evaluation of `constexpr` functions, as a wrong program cannot be run. A wrong attribute changes nothing that is evaluated. So the driver adds what `check` finds to the final diagnostics of a file, and not to those that it asks before it evaluates anything.

## Where to look

1. `lib/attributes/attributes.ml`: `check` is the walk, `place_of` says what a node is, and `check_arguments` is about what is in the parentheses.
2. `Attrs` in `lib/parser` reads them, and `attributes_after_name` in `lib/parser/types.ml` has the error for those after a name.
3. `Statement.attribute_declaration` in `lib/check/statement.ml` is for `[[fallthrough]];`. [check.md](check.md) says how a `switch` uses it.
