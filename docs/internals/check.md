# Interface and check

## Interface

`Interface.read` gives the type and the linkage of each function and variable at a module's top level, by symbol. `Interface.Type_syntax` turns a written type into a `Ty.t` and reports the types that are not implemented. The driver passes `Check` one map with the module's own values and those of the modules read so far.

Every declaration of a name must have the same type. The parts that differ become `Ty.Error`, which agrees with every type, so that the difference is reported once.

## Check

`Check.run` turns a `.c6` into a `Typed.t`: symbols instead of names, a type on every expression and a value for every literal, with no syntax. What was reported becomes `Typed.Invalid` or `Invalid_stmt`, and nothing is reported about those again.

- An expression is checked against a type (`expr`) or its type is found (`infer`).
- A literal, or arithmetic on nothing but literals, is *untyped* (`is_untyped`). It takes the type its context requires, or the other operand's. With neither it is an `int`, and a literal that needs a wider type is not implemented.
- `Constant.eval` evaluates the initializer of a module's variable. It rejects what a check would stop at run time.
- `Statement` gives each loop and `switch` a `Typed.label`, and finds the one that each `break` and `continue` means. `fallthrough;` becomes the `ending` of its clause.
- `Flow` decides whether the end of a body can be reached. A `return 0` is added to a function named `main` that returns `int`. This applies in every module, since a module is compiled without knowing whether it is the root.
