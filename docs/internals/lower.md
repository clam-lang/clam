# Lower

`Lower.run` turns a checked module into Core. It is given only modules with no errors, and raises on `Typed.Invalid`.

`Lower` itself has the functions, the variables and the imports of a module. The rest is in modules that only it can see, each of which uses only the ones before it:

- `Lower_type`: types.
- `State`: the names, the structs and the arrays of the module, and the part of the source that is being lowered.
- `Block`: when statements need a block, and how it is left.
- `Constant`: constants, and the values of variables.
- `Operation`: conversions, arithmetic, reads and writes, on values that are already there.
- `Expression`: expressions and places.
- `Statement`: statements.

Core is flat. An `operand` is a value that is already there: a constant, or what is in a place. An `rvalue` is one step that makes a new value from operands, and only it can fail a check. A statement has at most one `rvalue`, so an expression becomes a list of statements, each of which puts the result of a step in a temporary for the next one:

```
return a[i] + b[j];

unsigned long %1 = #check_index(i, a.len);
unsigned long %2 = #check_index(j, b.len);
int %3 = a.ptr[%1] + b.ptr[%2];
return %3;
```

The order of the statements is the order of evaluation, from left to right, and nothing is left for C to order.

A place is a root, which is a variable, and a flat list of projections from it: `p.next.count` is `p` with `Deref`, `Member next`, `Deref`, `Member count`. Finding one cannot fail, as the checks were made before.

`Core_build` makes the statements. A `'a Core_build.t` is a value with the statements that come before it, and `let*` puts them one after another. `operand` puts an `rvalue` in a temporary, unless it already is an operand.

A `Load` reads its place where it is used, which is after the statements of the operands that follow it. If one of those can write (a call, or an assignment to anything but a temporary), the earlier value is held in a temporary first (`both`, `in_order`, `hold`), as in `a + a++`. A temporary is never held again, as it is written once, before it is read, which `Core_check` checks.

- `&&`, `||` and `?:` become an `If` with an assignment of the same temporary in each arm (`select`).
- A `Block` only says how long the variables declared in it last. A `Temporary` does not count, as nothing points to one (`lasts`). One that declares nothing is left out (`block`), and so is one at the end of a function, a loop, an arm of an `if` or another block, as its variables last until the same place without it (`scope`).
- An `if` with an `else if` is a `Labeled` block with one `If` after another, each of which leaves the block at the end of its arm (`chain`). The condition of each needs statements before it, so inside one another they would nest deeper than a C compiler takes.
- Every loop becomes a `Loop`, with its condition before or after the body and a `Break` when it is false. `continue` is a `Break` out of a `Labeled` block around the body alone, so that the step of a `for` still runs.
- An enum is an integer of its underlying type. `#to_enum` is a `Core.Switch` with the values of the enumerators, whose default leads to a `Fail`.
- A `Convert` becomes a `Cast`, a `Compare` with zero or null if it is to `bool` (`is_not_zero`), or a `Floating_to_integer`, which is checked. `+=`, `++` and `--` convert what is in the place to the type they are computed in, and the result back.
- What `+=`, `++` and `--` store in a bit-field is checked to be in its range (`stored`). `Check` has already marked what `=` and an initializer store.
- A struct, a union or an enum union is a `Core.Adt`, and its body says which.
- A `switch` on an `Enum_union` is on its `Tag`, and a payload is a `Member` of the place it is in, so an operand that is in no place is put in a temporary first. So is one that is `volatile`, as its tag and payload would otherwise be two reads and could be of different cases. A case that binds a pointer still points into the original (`locate_union`).
- A `Core.Switch` only selects a label to break to. The `switch` is inside a block for its first clause, whose body follows it, both are inside a block for the second, and so on. The end of a body runs into the next one, as in C, and `break` is a `Break` out of the whole. The variables of the bodies are declared in front of all of that (`hoisted`), as they last until the end of the `switch`.
- A `Return` with something deferred holds its value in a temporary first (`return_value`). The rest of `defer` is done by `Check`, so the same statement can be lowered several times, each with its own locals and labels.
- An operation that can fail a check has the position of its operator, for the message.
- Every statement of Core has the span of the source that it was made from, for warnings of the C compiler: that of the innermost expression or statement of the source. `within` gives the state for a smaller part, and `Core_build.emit` puts the span of its `supply` on what it makes. The copies of a deferred statement have the same span. The text of Core does not show it.
- `p ?? q` becomes an `If` too, which tests `p` and gives it or `q`.
- A temporary has the type that `Core_type.of_rvalue` gives for its value. The type of a member is looked up in the struct that its place has (`member_ty`), and stored in the projection.
- `T*?` and `T*` are one type in Core. A `Coerce` between types that differ there, as to `void*`, becomes a `Cast`. In a constant, `Constant.eval` has recorded it, as an `As` in the path of an address or the type of a string or a function, and each becomes a `Cast` there. `Lower` never adds one to make a constant fit its variable, as that would hide a wrong address from `Core_check`.
- Arithmetic on floating types is a `Floating_arith`, which cannot fail a check and has no position. The negative of one is a `Floating_negate` and not a subtraction from zero, which would lose the sign of a zero.
- Many an `rvalue` has the type of its operand too. It comes from the typed tree, and the operand is lowered apart from it, so `Core_check` finds a mistake in either when it compares them.
- The place that is assigned to is found before the right side is evaluated. If the right side can write, the pointer or slice that leads to the place, and each index that is a variable, is held in a temporary (`Core_build.hold_place`).
- The values of a struct or a union are evaluated in the order written and put where its `layout` says.
- Core keeps the `const`, `volatile` and `restrict` that are in a type. They are where `Ty` has them: a pointer or a slice has the access to what it points to, a pointer has its `restrict`, and a `Core.slot` is what a variable, a member or a payload holds, with the access to the place itself. `Core_type.of_place` adds the access to what a place is in, so a member of a `const` struct is `const`. A `Load` drops a `restrict` of the value's own, as in C (`Core_type.drop_outer_restrict`). `Core_check` compares them like the rest of a type, and rejects an `Assign` to anything with a `const` in it other than a whole local, which gets its first value from one, and a plain read or `Assign` of what is `volatile`.
- The `const` of a parameter is in Core, but that of another local is not, as it is declared before it is assigned its first value. `Check` has already used it, and `Core_check` rejects one. The address of such a variable is therefore cast to the type that `Check` gave it (`address_of`): `&x` of a `const int x` is a `const int*`. A module's variable keeps its `const`.
- A `Coerce` that adds a qualifier becomes a `Cast`, as the two types differ. A slice that gets one is made again from its pointer and its length (`retyped`), as slices of `int` and of `const int` are two structs.
- A `volatile` read is an effect, so it is a statement that declares a temporary (`read`). It happens once, and in order with the others.
- An index becomes a `Check_position` around the index, which gives a `size_t`. An index into a pointer has none. The bounds of a slice are evaluated first, then the end is checked against the length and the start against the end.
- What a `Call` calls is a pointer to a function, and for one that is called by its name that is a constant (`call_by_name`). It has the signature, which `Core_check` checks the call against. It compares that with the import of the function, but one from a header has no import, so there it only compares the number of parameters. A macro that stands for a value is called too, with no arguments, and one that stands for a place has its address taken once.
- `void` is a `Core.Void`, a type with one value, `Zero Void`. It is what `return;` returns, and the payload of a case that has none. C's `void*` is a pointer to it. A call, a cast or a conditional of type `void` whose value is used is lowered to its effects, and the value is `Zero Void`, so a `Call` never declares a `void`.
- An abstract type is a `Core.Abstract`, with the symbol of the type. A value can only be a pointer to one, but the signature of a function that is only pointed to can have one in it by value.
- A slice is a struct in Core, whose type is a `Slice` and not an `Adt`, as it has no declaration. `Core_build` has its members (`slice_pointer`, `slice_length`). An empty slice literal points to the address `alignof(T)`, which is aligned and not null. Core does not work out an alignment: an `Align_of` is for the backend.
- A slice literal is an array and a slice of it. The array is a `Variable` with no name, as the slice points to it. It is declared without a value, and a branch moves such declarations in front of itself (`hoisted`), so that the array lasts as long as the block the literal is in. A loop does the same for its condition and step, as an array made there lasts until the loop ends. A `Temporary` is not moved, so in a loop it is a new one each time.
- The value of a module's variable is a `Core.static`, made from the `Typed.constant` that `Constant.eval` gave `Check` (`constant`). It is the only value in Core with others inside it, as there are no statements to compute it in. Its addresses are of variables or parts of them, which `Core_check` checks (`expect_address_of_variable`). An address starts at a variable, or at what a cast of an address points to (`Variable_at`), as in `&((B*)&a)->y`. The array of a slice literal in one becomes a variable of its own (`new_array`), in front of the one that it is for. Its symbol has an index that nothing in the module has (`Typed.next_index`, which `Resolve` counts), and a number for a name, which no name in a program is.
- A variable is declared before its initializer is evaluated, as it is in scope there.
