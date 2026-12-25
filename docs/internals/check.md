# Interface and check

## Interface

`Interface.read` gives what the names at a module's top level are: the type and the linkage of each function and variable, what each `type` stands for, and the members of each struct. The driver passes `Check` one `Interface.t` with the module's own and those of the modules read so far.

`Interface.Elaborate` turns a written type into a `Ty.t` and reports the types that are not implemented. `Check` uses it too, for the types in function bodies.

- A named type is only another name for its type, so `Ty.t` has no constructor for one. A type is defined when it is first used, which finds a type defined as itself.
- A struct is known by the place of its body (`Symbol.Struct_id`): the module, whether it is in the `.c6` or the `.c6i`, and the offset. Its members are in a separate map, and are elaborated after the names are bound (`Elaborate.finish`), so that a struct can have a pointer to itself. A member that has its own struct in it by value is reported and becomes `Ty.Error`, so that later phases can walk a struct's members without a check for cycles.

Every declaration of a name must have the same type. The parts that differ become `Ty.Error`, which agrees with every type, so that the difference is reported once.

## Check

`Check.run` turns a `.c6` into a `Typed.t`: symbols instead of names, a type on every expression and a value for every literal, with no syntax. What was reported becomes `Typed.Invalid` or `Invalid_stmt`, and nothing is reported about those again.

- An expression is checked against a type (`expr`) or its type is found (`infer`). `expr` inserts a `Coerce` where the types differ and `Ty.coerces` allows it. `==`, `!=` and `?:` do the same to one operand.
- `locate` says whether an expression is in a place, as a variable, a member of one or what a pointer points to is, or only a value. Reading, assigning to and taking the address of an expression all go through it.
- A braced initializer becomes `Members`, with every member once, in the order written. One that is left out is reported.
- The type that is required of a `?:` is required of each branch, so that a branch can be a braced initializer.
- A literal, or arithmetic on nothing but literals, is *untyped* (`is_untyped`). It takes the type its context requires, or the other operand's. With neither it is an `int`, and a literal that needs a wider type is not implemented.
- `Constant.eval` evaluates the initializer of a module's variable, which can be a struct or the address of a module's variable. It rejects what a check would stop at run time.
- `Statement` gives each loop and `switch` a `Typed.label`, and finds the one that each `break` and `continue` means. `fallthrough;` becomes the `ending` of its clause.
- `Flow` holds what is known at the point the check has reached: whether control can get there, which variables may have no value yet, and which optionals were found not to be null. `Statement` moves it along the paths of the function: `goto` and `arrive` join what is known where paths meet, as after a `break`. `Expression.condition` gives what is known where a condition holds and where it fails.
- An optional variable found not to be null is loaded as a `T*`. This is only for a variable whose address is taken nowhere in the module (`State.addressed`). At the start of a loop, everything the loop assigns to anywhere is forgotten (`Uses.assigned`), so one pass is enough.
- Where the end of a body can be reached, a `return 0` is added to a function named `main` that returns `int`. This applies in every module, since a module is compiled without knowing whether it is the root.
