# Lower

`Lower.run` turns a checked module into Core. It is given only modules with no errors, and raises on `Typed.Invalid`.

An expression becomes the statements that have its effects, then a Core expression with none. Calls, `++` and `--` are such statements. Operands are evaluated from left to right: when a later operand has effects, the value of an earlier one is held in a temporary first (`in_order`).

- `&&`, `||` and `?:` become a `Select`, or an `If` when a side that may not be evaluated has effects.
- `while` becomes a `Loop` that starts with the declaration and the condition, and leaves with `Break` when it is false.
- A variable is declared before its initializer is evaluated, as it is in scope there.

A Core expression can still fail a check, and Core does not say which of two operands fails first.
