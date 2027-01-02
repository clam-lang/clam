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

## A `noreturn` function has it in its `Interface.function_`

```c
// stops.clmi
[[noreturn]] void stop(int code);
```

```c
// main.clm
module stops = #include "stops";

int pick(int n) {
    if (n > 0) {
        return n;
    }
    stops::stop(1);
}                                  // fine: nothing gets here
```

The mark goes from the declaration to what it changes:

1. `Interface` gives `stop` the kind `Function { returns = Never_returns; ... }`. It is not in the signature, as `noreturn` is no part of a type: a pointer to `stop` is a `void(int)*`. The kind goes along with the value into module types, functors and the `.clmi`'s users, so nothing else has to carry it.
2. `Expression.call_function` stops the flow after a call whose callee is the name of such a function (`Flow.stop`), as a `return` does. So the end of `pick` is not reachable, and the missing `return` is not reported.
3. `Lower` puts a `#fail "returned";` after the call. Core is checked on its own (`Core_check`), and the type of a function does not say that it stays away, so Core has to say that it does not go on. The C has the same call of `clam_fail`, which clang knows does not return, so it does not warn that `pick` ends without a value.

Three places compare it, each where the parameters' names or the types are compared too: `Function_declarations` for a later declaration, `Matching` for a module against its module type, and `Externs` for two modules that declare one function of C.

### The C says it only of a function of C

`[[noreturn]] extern void quit(int code);` is a `C_symbol` with `never_returns`, and its declaration in the C has `[[noreturn]]`. C23 wants every file that declares a function to agree on it, and the behavior is undefined if they do not (6.7.13.7). The C file that defines `quit` is not ours, so what the program says of it is passed on.

A function of Clam has no `[[noreturn]]` in the C. A module type can hide that it does not return:

```c
module type Plain {
    void stop(int code);
}

module plain : Plain = #include "stops"; // `stop` is not `noreturn` here
```

The C of this module declares the `stop` of `stops`, and knows it only as `Plain` has it. With the attribute, `stops.c` and this file would differ, which is undefined. Without it nothing is lost: the check has made sure that `stop` does not return, and `clam_fail` tells clang.

### The functions of a header

`__attribute__((noreturn))` is a part of the type of a function for clang, and `[[noreturn]]` and `_Noreturn` are not. So `C_headers.returns` asks for the type and reads the declaration as clang writes it (`Header_attributes.is_noreturn` in `lib/c_headers`). One declaration of several is enough, as it is for clang.

## `nodiscard` is asked for where a value is thrown away

```c
[[nodiscard]] type Error = struct {
    int code;
};

Error save(int n) {
    return { n };
}

int main() {
    save(1);                       // warning: unused `Error` that must be used
    (void)save(1);                 // fine: the cast says that it is meant
    return 0;
}
```

A function has the mark in its `Interface.function_`, beside `returns`. A type has it in `Interface.Nodiscard_types`, a table of its own: it is not in the `Ty.t`, as no two types differ by it.

The table has the body of a struct, a union, an enum or an enum union, or the symbol of an abstract type. Other names for the type, as `type Failure = Error;`, lead to the same body. A mark is put there when `Interface` reads the definition (`mark_nodiscard`), and is copied where a type is made from another:

| What is made | From | By |
|---|---|---|
| `m::Error`, for a `module m : Save = disk;` | the `Error` of `Save` | `mark_nodiscard` if it stays abstract, `Elaborate.instantiate` if it has a body |
| the `Error` that a `.clm` defines | the `type Error;` of its `.clmi` | `mark_nodiscard` |
| `a::Both`, for a `module a = twice(disk);` | the `Both` in the body of `twice` | nobody: `Nodiscard_types.find` looks for the type in the functor |

`Statement` checks the two places that throw a value away, a statement that is an expression and the lists of a `for`, with `Expression.ignored`. That is `infer`, and then a look at what came out. It follows the tree and the checked value side by side: the tree has the parentheses and the `(void)` that were written, and the value has the function and the type. In `a ? next() : 0` it goes into both branches, and in `(long)next()` into what is cast.

### What a header says is read from the text of clang

`__attribute__((warn_unused_result))` of a header is the same as `[[nodiscard]]`. Libclang has a node for both below a function, a struct, a union or an enum (`Clang.Must_be_used`), but not the text, so `Header_attributes.nodiscard` takes that from the declaration as clang writes it.

An enum of a header is an integer in Clam. What it says is put with each function that returns one, so a call through a pointer is not warned of. A typedef can have `warn_unused_result` too, which only clang and GCC know. It is not read.

`clamc` warns of what the headers say without `_FORTIFY_SOURCE`, as it does not define that. With it, glibc marks many more functions, such as `read` and `system`. A `clang` that defines it, as that of nix does, sees these in the C, but warnings of `-Wunused-result` are off there. So the warnings are the same wherever a module is compiled.

## `deprecated` is looked at where the names are

```c
[[deprecated("use `next`")]] int before(int n) {
    return n - 1;
}

int main() {
    return before(1);              // warning: use of deprecated function `before`
}
```

The phases note what each name of a file stands for, for an editor (`Named.name`). A warning is needed at just these names, so the mark travels with them, and no phase has to look for a deprecated name itself:

1. Each thing that can be deprecated has its mark where it is looked up:

   | What | Where the mark is |
   |---|---|
   | a function, a variable, a type or a constant of a module | its `Modules.entity` |
   | a module, a functor or a module type | `Modules.deprecated_module` and `deprecated_module_type`, by its name in the module around it |
   | a member or a case | `Interface.Deprecated_members`, by its body |
   | what a function declares | `Resolve.t` |

2. Where a name is noted, `Named.name.deprecated` is what the mark of its referent says.
3. `Deprecated_uses.warnings` takes the names of a whole file, and warns of those that use something with a mark.

A module or a module type has the mark by its name, and not in itself, as the name is what is deprecated: after `[[deprecated]] module slow = fast;`, `fast` is not.

What a module has from a module type is a copy of what the module type declares, with the same mark. So `plain::next()` is as `Plain` says, and not as the function behind it. `Modules.hidden_deprecations` compares the two where a module gets a module type, for the warning that one is hidden.

### A value in braces can be for a member without its name

In `Pair pair = { 1, 2 };` the `2` is a use of the second member of `Pair`, and no name is there. When the check finds the place of a value without a designator, it notes the value if the member has a mark (`State.fill_member`). These are a list of their own, `Typed.t.deprecated_filled`, and `Deprecated_uses` warns of them too. They are not among the names, as an editor would take the `2` for the name of the member.

### A declaration that is deprecated is left out

`Deprecated_uses` looks for these declarations only if there is a use to report. It finds them in the tree: a node with the attribute, or one that declares a deprecated name. The second is for a `.clm`, where `int before(int n) { ... }` has no attribute if its `.clmi` has it.

### A compile without the attribute makes no names

The phases keep a few words for each name, and the `Named.name`s are made when an editor asks, as most compiles do not need them. `Attributes.check` says whether a file has something `deprecated` (`has_deprecated`), which its artifact keeps too. If none of the files that were read has, the driver does not make the names, and there is nothing to warn of.

### Clang warns of the names of a header

Clang knows what `__attribute__((deprecated))` says, and [`C_warnings`](../../lib/c_warnings/c_warnings.mli) shows its warnings in the `.clm`. So an entity of a header has no mark here.

## The errors do not stop `constexpr`

An error in a name or a type stops the evaluation of `constexpr` functions, as a wrong program cannot be run. A wrong attribute changes nothing that is evaluated. So the driver adds what `check` finds to the final diagnostics of a file, and not to those that it asks before it evaluates anything.

## Where to look

1. `lib/attributes/attributes.ml`: `check` is the walk, `place_of` says what a node is, and `check_arguments` is about what is in the parentheses.
2. `Attrs` in `lib/parser` reads them, and `attributes_after_name` in `lib/parser/types.ml` has the error for those after a name.
3. `Expression.never_returns` in `lib/check` is where a call stops the flow, and `Function.check_end` has the error for a `noreturn` function that can return.
4. `Expression.ignored` warns of a result that nothing uses, and `Nodiscard_types` has the types that it asks for.
5. `Deprecated_uses` has the warnings for deprecated names, and `Named` what each name carries.
6. `Statement.attribute_declaration` in `lib/check/statement.ml` is for `[[fallthrough]];`. [check.md](check.md) says how a `switch` uses it.
