# Lower

`Lower.run` turns a checked module into Core. It is given only modules with no errors, and raises on `Typed.Invalid`.

An expression becomes the statements that have its effects, then a Core expression with none. Calls, `++` and `--` are such statements. Operands are evaluated from left to right: when a later operand has effects, the value of an earlier one is held in a temporary first (`in_order`).

- `&&`, `||` and `?:` become a `Select`, or an `If` when a side that may not be evaluated has effects.
- A `Block` only says how long the variables declared in it last. One that declares nothing is left out (`block`), and so is one at the end of a function, a loop, an arm of an `if` or another block, as its variables last until the same place without it (`scope`).
- An `if` is inside a `Block` only if its header declares something, so that a chain of `else if` stays a chain in C.
- Every loop becomes a `Loop`, with its condition before or after the body and a `Break` when it is false. `continue` is a `Break` out of a `Labeled` block around the body alone, so that the step of a `for` still runs.
- An enum is an integer of its underlying type. `#to_enum` is a `Core.Switch` with the values of the enumerators, whose default leads to a `Fail`.
- A `Convert` becomes a `Cast`, a `Compare` with zero or null if it is to `bool` (`is_not_zero`), or a `Floating_to_integer`, which is checked. `+=`, `++` and `--` convert what is in the place to the type they are computed in, and the result back.
- What `+=`, `++` and `--` store in a bit-field is checked to be in its range (`stored`). `Check` has already marked what `=` and an initializer store.
- A struct, a union or an enum union is a `Core.Adt`, and its body says which.
- A `switch` on an `Enum_union` is on its `Tag`, and a payload is a `Payload` of the place it is in, so an operand that is in no place is put in a temporary first. So is one that is `volatile`, as its tag and payload would otherwise be two reads and could be of different cases. A case that binds a pointer still points into the original (`locate_union`).
- A `Core.Switch` only selects a label to break to. The `switch` is inside a block for its first clause, whose body follows it, both are inside a block for the second, and so on. The end of a body runs into the next one, as in C, and `break` is a `Break` out of the whole. The variables of the bodies are declared in front of all of that (`hoisted`), as they last until the end of the `switch`.
- A `Return` with something deferred holds its value in a temporary first (`return_value`). The rest of `defer` is done by `Check`, so the same statement can be lowered several times, each with its own locals and labels.
- An operation that can fail a check has the position of its operator, for the message.
- `p ?? q` becomes a `Select`, with `p` held in a temporary, as it is both tested and used.
- A temporary has the type that `Core_type.of_expr` gives for its value. The type of a member is looked up in the struct that its place has (`member_ty`), and stored on the `Member` or `Payload`.
- `T*?` and `T*` are one type in Core. A `Coerce` between types that differ there, as to `void*`, becomes a `Cast`. In a constant, `Constant.eval` has recorded it, as an `As` in the path of an address or the type of a string or a function, and each becomes a `Cast` there. `Lower` never adds one to make a constant fit its variable, as that would hide a wrong address from `Core_check`.
- Arithmetic on floating types is a `Floating_arith`, which cannot fail a check and has no position. The negative of one is a `Floating_negate` and not a subtraction from zero, which would lose the sign of a zero.
- The place that is assigned to is found before the right side is evaluated. If the right side has effects, the pointer or slice that leads to the place, and each checked index, is held in a temporary (`held_place`).
- The values of a struct or a union are evaluated in the order written and put where its `layout` says.
- `const` is not in Core. The checker has already used it. `volatile` is not in Core's types or places either, but in the statements `Read_volatile` and `Write_volatile`.
- A `volatile` read is an effect, so it is a statement that declares a temporary (`read`). It happens once, and in order with the others.
- An index becomes a `Check_position` around the index, which gives a `size_t`. An index into a pointer has none. The bounds of a slice are evaluated first, then the end is checked against the length and the start against the end.
- A slice that is not cheap to read twice is held in a temporary, as both its pointer and its length are used.
- `void` is a `Core.Void`, a type with one value, `Zero Void`. It is what `return;` returns, and the payload of a case that has none. C's `void*` is a pointer to it. A call, a cast or a conditional of type `void` whose value is used is lowered to its effects, and the value is `Zero Void`, so a `Call` never declares a `void`.
- An abstract type is a `Core.Abstract`, with the symbol of the type. A value can only be a pointer to one, but the signature of a function that is only pointed to can have one in it by value.
- A slice literal is a temporary array and a slice of it. The array is declared without a value, and a branch moves such declarations in front of itself (`hoisted`), so that the array lasts as long as the block the literal is in. A loop does the same for its condition and step, as an array made there lasts until the loop ends.
- The value of a module's variable is an expression too, made from the `Typed.constant` that `Constant.eval` gave `Check` (`constant`), so there is nothing left in it to compute. `Core_check` checks that (`expect_constant`). The array of a slice literal in one becomes a variable of its own (`new_array`), in front of the one that it is for. Its symbol has an index that nothing in the module has (`Typed.next_index`, which `Resolve` counts), and a number for a name, which no name in a program is.
- A variable is declared before its initializer is evaluated, as it is in scope there.

A Core expression can still fail a check, and Core does not say which of two operands fails first.
