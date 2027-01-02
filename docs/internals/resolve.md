# Resolve

`Resolve` finds which definition each name in a function body stands for. `Modules` has already read the names at the top level of the file ([modules.md](modules.md)). This phase adds the parameters, the local variables, the local types and the enumerators in functions, and then looks up every use, in an expression or in a type.

```
 names of the top level        syntax of the .clm
 (Modules.t)                   (Ast.file)
              \                 /
               \               /
                  Resolve.run
                 /           \
   a symbol for each          diagnostics
   definition and use
   (Resolve.t)
```

## One function, name by name

```c
int scale(int n) {
    int doubled = n * 2;
    if (doubled > 10) {
        int n = 10;
        return n;
    }
    return doubled + n;
}
```

`Modules` has given `scale` the symbol `scale#0`. `Resolve` goes through the function from top to bottom and carries a scope: the names that can be used at this point, each with its symbol.

| At | What happens | Scope after it |
|---|---|---|
| `int n` | defines `n#1` | `n#1` |
| `int doubled` | defines `doubled#2` | `n#1`, `doubled#2` |
| `n * 2` | uses `n#1` | the same |
| `doubled > 10` | uses `doubled#2` | the same |
| `int n = 10;` | defines `n#3` | `n#3`, `doubled#2` |
| `return n;` | uses `n#3` | the same |
| `}` | the block is over | `n#1`, `doubled#2` |
| `doubled + n` | uses `doubled#2` and `n#1` | the same |

The two `n` are two symbols, so no later phase can mix them up. Core shows them apart too (`clamc --emit-core`, with its own numbers):

```
int scale(int n%0) {
  int doubled;
  doubled = n%0 * 2;
  bool %3 = doubled > 10;
  if (%3) {
    int n%4;
    n%4 = 10;
    return n%4;
  }
  int %5 = doubled + n%0;
  return %5;
}
```

## A name is known by where it starts

The result has two maps, one for definitions and one for uses. Both go from an offset in the file to a symbol. The text `n` would not do as a key, as it stands for two things above. The offset that a name starts at is unique in a file.

## An editor gets the names of what a function declares, and of its paths

Beside the maps, the result has a list for an editor (`Resolve.names`): each name that declares a parameter, a variable, a type or an enumerator, and each name of one word that uses one, with its span and its symbol, as a `Named.name`. In `scale` above these are the two `int n`, `int doubled`, and the `n` and `doubled` that use them. The driver makes a table of the file from it, with what the check notes ([semantic.md](semantic.md), "What a function declares is noted where `Resolve` declares it").

A path that is looked up in the module is noted too, with what `Modules.lookup` gave: the symbol of its last name, and the module of each name before it. In `return shape::sum(p);` that is `shape`, the module, and `sum`, the function. A name that is not found is left out, and the modules before it are kept ([semantic.md](semantic.md), "A path is noted by the phase that looks it up").

Every compile keeps these names, as it does not know whether an editor will ask. Each such name costs a cons and a block of the span and the symbol. To pay for that, the result is filled in place while a file is resolved: it used to be an immutable record that was copied at each name that was declared or used, and that copy cost more than the names do now. So a compile allocates about as much as before: `stages/resolve` and `scaling/locals/2000` allocate the same, to 0.01%. Only the start of each expression that `Resolve.in_initializer` resolves costs three words more, as its result is now a record of its own: `scaling/enum-values/2000`, with a constant for each of 2,000 enumerators, allocates 0.15% more. The `Named.name`s are made only when an editor asks for them, or if something is `deprecated`. A path costs a cons, as what the lookup gives is kept as it is; see [semantic.md](semantic.md) for what that costs in all.

## A scope never changes

A scope is an immutable value. Going through a statement gives the scope after it, and only a declaration makes that a different one. At the end of a block nothing has to be undone: what follows the block goes on with the scope from before it.

## Where a name is looked for

- A path of one name is looked up in the scopes of the function, from the inside out, and then in the module.
- In a longer path, such as `shape::Point`, every name but the last is a module, so the function's scopes are not asked.
- Types and values share one namespace, so a local variable hides a type of the same name.

```c
type Color = enum { Red };

int f() {
    int Color = 3;
    Color c = Red;
    return Color;
}
```

```
error: expected a type
    ┌─ main.clm:5:5
  5 │      Color c = Red;
    │      ^^^^^ not a type
```

## When a name comes into scope

| Declared | In scope from |
|---|---|
| a parameter | the start of the body, in the same block as the body, as in C23 |
| `int x = e;` | before `e`, as in C23 |
| `auto x = e;` | after `e`, as the type of `x` is inferred from it |
| `constexpr int N = e;` | as the variable above it, so `N` in `e` is this `N`, which `Check` reports as a cycle |
| `type T = U;` | before `U`, so that `T` can have a pointer to itself |
| an enumerator | the end of its own declaration in the body, as in C23, and then in the scope of the declaration that its type is written in: after the name that a `type` gives, and before the variables of the declaration |

The last row makes this work, where `Small` is declared by the type of the variable that it initializes, and `Big` is used in the length of an array:

```c
int f() {
    enum { Small, Big = Small + 2 } size = Small; // `Small` in `Small + 2` is the one before it
    int[(int)Big] counts = { 1, 2 };              // `Big` is 2
    return size == Big ? counts[0] : counts[1];
}
```

So the names in the length of an array, the width of a bit-field and the value of an enumerator are looked up here too, where they are written. `Check` asks for them when it evaluates the constant ([check.md](check.md), "A constant in a type is evaluated by `Check`"). An enumerator below in the same body is not in scope yet, which is C's rule and differs from the top level:

```c
int g() {
    type Order = enum { First = Second, Second }; // error: cannot find `Second` in this scope
    return 0;
}
```

As the parameters are in the block of the body, `int f(int n) { int n = 1; return n; }` is an error: ``the name `n` is declared multiple times``.

## Each clause of a `switch` is a block

In C the clauses share one block, so a name of an earlier clause is still in scope. In Clam it is not, and it must not silently mean something else, such as an `x` outside of the `switch`. So a scope also has the names that earlier clauses declare (`other_cases`), and a use of one is reported:

```c
int f(int n) {
    switch (n) {
        case 0:
            int x = 1;
            return x;
        default:
            return x;
    }
}
```

```
error: cannot use `x` from another case of the `switch`
    ┌─ main.clm:7:20
  4 │              int x = 1;
    │                  - declared in this case
    ·  
  7 │              return x;
    │                     ^ not in scope in this case
    = note: each case of a `switch` is its own scope
    = help: declare `x` before the `switch` to share it
```

## What is left to other phases

| Name | Found by | Why |
|---|---|---|
| the types in declarations at the top level, with the names in their lengths | `Interface` | it reads those declarations, and asks `Resolve.in_initializer` for the names in a constant |
| what is wrong with a name in the initializer of a `constexpr` constant, or in an index that the length of a `T[*]` is counted from | `Interface` | it evaluates them with `Resolve.in_initializer`, also in a `.clmi`. `Resolve.run` still finds those names, for an editor, but does not report them again |
| `width` in `size.width`, and methods | `Check` | the type of `size` has to be known |
| `.circle` in `case .circle(r):` | `Check` | it is a case of the type of the operand. The `r` is declared here, in the body of the clause |
| `outer` in `break outer;` | `Check` | a label is not an ordinary name |

## Of an included module, only some functions are resolved

This phase comes before `Interface`, as a type can call a `constexpr` function, whose body then has to be known:

```c
constexpr int twice(int n) { return 2 * n; }
int[twice(2)] cells = {};
int plain(int n) { return n; }

module type Any {}
module cell(elem : Any) {
    int four = twice(2);
}
```

| The file is | Resolved before `Interface.read` | Later |
|---|---|---|
| the one that is compiled | all of it (`Resolve.run`) | |
| included | `twice` (`Resolve.constexpr_functions`) | `four`, if the functor is applied (`Resolve.functors`), and never `plain` |

`Resolve.functors` goes on from the result for `twice`, so the numbers of the symbols stay unique in the file.

## Where to look

1. `lib/resolve/resolve.mli`: the result, with an example of the offsets.
2. `scope` in `lib/resolve/resolve.ml`, then `path`, which looks a name up, and `case_clause`.
3. `lib/symbol/symbol.mli`: what a symbol is.

`clamc -fresolve-only FILE` runs the phases up to here, and the cases in `test/cases/resolve/` run it.
