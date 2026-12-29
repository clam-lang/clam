# Performance

`clamc` takes about 1.5 s for SQLite, one module of 108,000 lines.

## Accidentally quadratic code

The cost for one item must not grow with the number of items. Avoid it while writing, when it costs nothing:

| Antipattern | Instead |
| --- | --- |
| Searching a list for each item | Build a `Map` or a `Set` once |
| `List.nth`, `List.length` or `Map.cardinal` in a loop | An array, or a counter in the fold |
| `xs @ [ x ]` in a loop | `x :: xs`, and `List.rev` after the loop |
| Making a list or a scope again for each item | Add the item to the one there is |
| Scanning a whole table for each item | Go through the table once and collect a `Set` |
| Going through the whole file for each diagnostic | Find the line starts once (`Source.Lines`) |
| Combining two large sets that are mostly the same one | Compare with `==` first (`join` in `lib/check/flow.ml`) |
| Doing the same slow work for each module that asks | Remember the result by its inputs (`C_headers.import`) |

To check, generate a program with 2000, 4000 and 8000 of the thing and time `clamc -o /dev/null` on each. The time should double.

## When not to fix it

Simple code comes first. A fix that adds a data structure, a cache or a second form of a function has to save time that someone would notice, on a program that someone would write. Measure that too, not only 8000 of one thing: a struct of 100 members, a sum of 20 terms, 200 errors, SQLite.

Some steps are quadratic and are left so for this reason:

- finding a member of a struct
- evaluating the operands of a long chain of operators in `Failures`
- a diagnostic with a related span far away, as Grace reads all the lines between
- a C struct with many structs with no tag in it
- a long chain of structs, where each has the one before it in it by value: the check for a type with no end, and `Ty.is_assignable`, go through all that is inside, for each struct and for each argument of a functor
