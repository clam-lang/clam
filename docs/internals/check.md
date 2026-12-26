# Interface and check

## Interface

`Interface.read` gives what the names at a module's top level are: the type and the linkage of each function and variable, what each `type` stands for, and the members of each struct. The driver passes `Check` one `Interface.t` with the module's own and those of the modules read so far.

`Interface.Elaborate` turns a written type into a `Ty.t` and reports the types that are not implemented. `Check` uses it too, for the types in function bodies.

- `Target` has what the machine decides: the sign of `char`, and which types `int64_t` and `wchar_t` are. The only target is the machine the compiler was built for.
- `Prelude` has the names that every module has without an include, such as `size_t`. `Modules.lookup` finds them where the module has no such name, and `Interface.prelude` has their types.
- A named type is only another name for its type, so `Ty.t` has no constructor for one. A type is defined when it is first used, which finds a type defined as itself.
- A struct is known by the place of its body (`Symbol.Body_id`): the module, whether it is in the `.clm` or the `.clmi`, and the offset. Its members are in a separate map, and are elaborated after the names are bound (`Elaborate.finish`), so that a struct can have a pointer to itself. A member that has its own struct in it by value is reported and becomes `Ty.Error`, so that later phases can walk a struct's members without a check for cycles.
- `Ty.t` is the type of a value, which has no qualifiers. What a variable, a member, an element or a pointee holds is a `Ty.slot`, a type with its `const` and `volatile`. A signature has only the types of its parameters, since a `const` parameter is `const` only in the body (`Elaborate.param_qualifiers`).
- An enum is known by the place of its body too, and `Ty.enum` has its underlying type. Its enumerators are in a map beside that of the structs. `Elaborate.finish` gives those of the bodies seen, which `Interface` and `Check` keep as constants (`Interface.Enumerator`) under the symbols that `Modules` and `Resolve` gave the names.
- The length of an array and the value of an enumerator are evaluated by `Check.constant`, which `Interface.read` is given as an argument, since `Check` depends on `Interface`. The only names such an expression can have in it, until there is `constexpr`, are the enumerators before it in the same body, which it is given with the types that C23 has for them until the body ends.
- `Elaborate.finish` also checks that each body, and each array that was written, is smaller than 2^60 bytes, which is what clang accepts. That waits until the bodies are known, as an array can be of a struct that comes later. `Layout` works out the size and the alignment that C gives a type. Only the innermost type that is too large is reported.

Every declaration of a name must have the same type. The parts that differ become `Ty.Error`, which agrees with every type, so that the difference is reported once.

### Abstract types

`Ty.Abstract` is a type seen from outside the module that defines it, and has that type's symbol. It equals only itself.

- While a `.clm` is read, each type its interface declares abstract gets its definition, and `Ty.define` puts the definition in the types the interface gave. Nothing after `Interface.read` meets one of the module's own abstract types.
- One that the `.clm` does not define has been reported by `Modules`, and becomes `Error`.
- `Elaborate` rejects an abstract type where a size is needed. A parameter or a result can have one, so `Check` rejects defining and calling such a function.
- C passes no array by value. `Interface` rejects one that an `extern` function takes or returns, and then, when the members of every struct are known, one in any function type that `Ty.passed_in` finds in the type of an `extern` declaration.

## Check

`Check.run` turns a `.clm` into a `Typed.t`: symbols instead of names, a type on every expression and a value for every literal, with no syntax. What was reported becomes `Typed.Invalid` or `Invalid_stmt`, and nothing is reported about those again.

- An expression is checked against a type (`expr`) or its type is found (`infer`). `expr` inserts a `Coerce` where the types differ and `Ty.coerces` allows it. `==`, `!=` and `?:` do the same to one operand.
- `locate` says whether an expression is in a place, as a variable, a member or element of one or what a pointer points to is, or only a value. Reading, assigning to and taking the address of an expression all go through it. What is assigned to must have nothing `const` in it (`Ty.is_assignable`).
- A place that is read or assigned to is a `Typed.access`, which has whether what it holds is `volatile`. A place that is only pointed to has no such mark. Nothing is found out about such an optional, as each read can differ.
- `Integer.t` is every integer type of C, with its width, its sign and the values it has. Two are one type only if C says so. Values are arbitrary-precision (`Z.t`), in literals and in constants, and are checked or wrapped to the type after each operation.
- `Floating.t` is `float`, `double` or `long double`, and the last says which format the target has it in. A `Floating.value` is exact, as an OCaml `float` could not hold one of 80 or 128 bits, and each operation rounds its result once to the type.
- Arithmetic is C's. `Expression.promote` makes the integer promotions, and `usual_conversions` brings two operands to the type `Ty.common` gives. A shift only promotes each. Every conversion is a `Convert`, also those that an assignment or an argument makes (`require`), so nothing after `Check` has to know the rules. The conversion of a literal is folded into it. `require` rejects a constant that does not fit (`Constant.converted_badly`), wherever it is in the function. Operands and casts do not go through it.
- A comparison, `!`, `&&` and `||` are of type `Bool` in the `Typed.t`, with a `Convert` to `int` around them. A condition takes that off again (`truth_in`), so that what it says of an optional is still found.
- `+=` and the like have the type that they are computed in beside the type of the target. `++` and `--` promote the target.
- A cast becomes a `Convert` between numbers, or a `Coerce` between pointers. `(T)(x)` is an `Expr_call` in the tree, and `call` makes it a cast when `type_in_parens` finds that `T` names a type. `misread_cast` reports the casts that the tree has as something else, `(T)-x` and `(T)(x).y`, wherever an expression is checked or located.
- `#to_enum` becomes a `To_enum`. `Macro.conversion` says whether a macro is one. An argument such as `f(x)`, which the parser cannot tell from a type, is read as an expression with `Type_or_expr.as_expr`.
- A bit-field is a `Ty.field` with `bits`, and one with no name is padding, which has an index but is no member. `bits` has the type that C is given, whose sign can be another than the member's: C compilers have an enum with no fixed type and no negative value be unsigned there (`Ty.enum.in_bits`).
- A member that its packing leaves unaligned has `is_unaligned`, and nothing in it can be pointed to, unless its type can be anywhere (`Expression.is_unaligned`).
- `find_member` gives a member with the anonymous members it is in, and `.` goes through each.
- A braced initializer of a struct or a union becomes `Members`: the values in the order written, and a `layout` that says where each goes. A value is for a path, as it can be in an anonymous member. A member that is left out is reported (`missing_in`), and so is a second one of a union (`clash_of`). For an array it becomes `Elements`, and for a slice a `Slice_literal`. Of an array with too many values, `excess_elements` checks those that have an element first: where the inner braces of one are left out, that is reported, as which values are too many is not known. `{}` for an array, a struct or a union that has a zero (`Ty.has_zero`) becomes `Zeroes`.
- A function is located as `Function_at`, with a pointer to it, which is its value. `Typed.Call` has a pointer to call, and `Lower` makes a call of a function's name a direct one.
- `Typed.sequence` is what can be indexed: an array in a place, a slice or a pointer. An array that is converted to a slice becomes a `Part` with no bounds, the same as `xs[..]`.
- The type that is required of a `?:` is required of each branch, so that a branch can be a braced initializer. That holds inside other braces too: `member_value` requires the type of a member or an element of a value that is or can be braces (`can_be_braced`). Any other value for a struct or an array has its type inferred first, to find where inner braces were left out. If it is a type of numbers, the branches first convert to one type, as in C.
- A string literal becomes a `Text` of its units, which `Text.units` decodes. Its type says whether it is a slice of them or, for `c"..."`, a pointer to them.
- A literal has the type that C gives it (`Literal.integer_type`).
- `Constant.eval` evaluates the initializer of a module's variable, which can be a struct, an array, a slice, or the address of a module's variable or of a part of one. It rejects what a check would stop at run time.
- `Failures.in_function` finds the checks that are certain to fail, in the `Typed.t` of a whole function. It reports the innermost operation that fails, and asks `Constant.undefined_with` where only one operand is constant.
- What is stored in a bit-field becomes an `In_range` (`Expression.stored`), unless the bit-field has every value of its type. For `+=`, `++` and the like, `Lower` checks the result by the `range` of the member.
- `Statement` gives each loop and `switch` a `Typed.label`, and finds the one that each `break` and `continue` means. The end of a clause's body leads to the next clause, so `Typed` has nothing for `[[fallthrough]];`. `Flow` remembers whether every path to a point has met one (`mark_fallthrough`), and the warning is for the end of a body that can be reached and is not marked. `next` in the context says whether a case comes right after a statement: anywhere else `[[fallthrough]];` is an error.
- A `defer` is rewritten here. `Statement.defer` makes a `Deferred.t`, which is in the context for the rest of its block. Each exit (`break`, `continue`, `return` and the end of the block) checks the deferred statements it runs again, from the syntax, with what `Flow` knows there, and puts the result before the jump. For a `return` they are in the `Return`, as they run after its value is known. Nothing is copied to an exit that control cannot reach.
- What is found wrong at each exit is collected (`State.collecting`), and `Deferred.conclude` reports it at the end of the block, each error once. An error that is not at every exit, or would not be there if the statement ran where the `defer` is, also points at the exit. A warning is reported only if it is at every exit, as code that is unnecessary at one can be needed at another. A statement that never runs is checked once at the `defer`.
- A statement is checked as many times as its block has exits, and one in a nested `defer` as many times as the product of them. Real code has few of both.
- Inside a deferred statement, the context has only the loops and what is deferred inside it. `within` keeps the loops outside, to tell a jump out of the statement from one that has nothing to leave.
- An enum union is a `Ty.body` beside those of the structs, with its cases as fields, where `Void` is a case with no payload. A value of one is a `Case_of`.
- `Cases` checks the labels of a `switch`. On an enum union a label becomes a `Case`, and what it binds the `bound` of its clause: a variable that `Lower` declares at the start of the body.
- A `switch` on an enum or an enum union has a case for each enumerator or case, or a `default`. With no `default` its `otherwise` is `Impossible`: control does not go past it for want of a case, and `Lower` makes such a value a failed check.
- `Flow` holds what is known at the point the check has reached: whether control can get there, which variables may have no value yet, and which optionals were found not to be null. `Statement` moves it along the paths of the function: `goto` and `arrive` join what is known where paths meet, as after a `break`. `branch` does this for the two sides of an `if` or a `?:`. `Expression.condition` gives what is known where a condition holds and where it fails.
- An optional variable found not to be null is loaded as a `T*`. This is only for a variable whose address is taken nowhere in the module (`State.addressed`). At the start of a loop, everything the loop assigns to anywhere is forgotten (`Uses.assigned`), so one pass is enough.
- `Check.check_end` reports a body whose end can be reached in a function that must return a value, `main` included.
