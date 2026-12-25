# Lower

`Lower.run` turns a checked module into Core. It is given only modules with no errors, and raises on `Typed.Invalid`.

An expression becomes the statements that have its effects, then a Core expression with none. Calls, `++` and `--` are such statements. Operands are evaluated from left to right: when a later operand has effects, the value of an earlier one is held in a temporary first (`in_order`).

- `&&`, `||` and `?:` become a `Select`, or an `If` when a side that may not be evaluated has effects.
- Every loop becomes a `Loop`, with its condition before or after the body and a `Break` when it is false. `continue` is a `Break` out of a `Labeled` block around the body alone, so that the step of a `for` still runs.
- A `Core.Switch` only selects a label to break to. The `switch` is inside a block for its first clause, whose body follows it, both are inside a block for the second, and so on. A clause ends with a `Break` out of the whole, unless it falls through.
- An operation that can fail a check has the position of its operator, for the message.
- `p ?? q` becomes a `Select`, with `p` held in a temporary, as it is both tested and used.
- `T*?` and `T*` are one type in Core. A `Coerce` between types that differ there, as to `void*`, becomes a `Cast`.
- The place that is assigned to is found before the right side is evaluated. If the right side has effects, the pointer that leads to the place is held in a temporary (`held_place`).
- The values of a struct are evaluated in the order written and put in the order of the members.
- `Core.structs` is sorted so that a struct comes after those it has in it by value, as C needs.
- A variable is declared before its initializer is evaluated, as it is in scope there.

A Core expression can still fail a check, and Core does not say which of two operands fails first.
