# C backend and driver

## C backend

`C_backend.emit` writes a module as C23 for a debug build. The other two modes are not implemented.

- A name in a module becomes `c6_<module>_<hash>_<name>`, where the hash is of the absolute path of the module's file. The C therefore differs between checkouts. What the program declares `extern` is `c6_extern_<name>`, linked to the symbol by an `__asm__` label, as a header in the same file can declare it too. A struct's tag ends in the offset of its body instead, with an `i` or an `m` for the file it is in, so every module that uses the struct gives it the same tag. A member is known by its index.
- Arithmetic that is checked calls a function such as `c6_add_int`, one for each operator and integer type, defined at the top of every file (`Prelude.text`). It calls `c6_fail` when the check fails, which is in a file of its own (`Prelude.runtime`). Each call of a checking function has the line and column of the operator, and `c6_file` at the top of the file names the source.
- Arithmetic on every integer type goes through these functions, except `&`, `|` and `^`. `Check` has promoted the operands, so there are none for a type narrower than `int`. Unsigned ones wrap. The count of a shift can have another type, and is passed as an `unsigned long long`.
- A `Volatile` place is written as an lvalue of a `volatile` type, `*(volatile typeof(x)*)&x`. C23 makes any access through one a volatile access, so nothing is declared `volatile`.
- Floating arithmetic is C's own operators. A floating constant is written in hexadecimal, which is exact, and an infinity or a NaN as a call of a compiler's builtin.
- A floating number becomes an integer after a check that it is between two `double`s, or two `long double`s if it is one, the nearest on each side that do not fit (`Floating.truncatable`), since the largest `long` is not a `double`.
- The headers of what a module uses are included after `Prelude.text`, and what they declare is called by its name. A struct from a header has a type of its own here, with the same layout, because an array in it is a value. A pointer to one is cast where it is passed or returned, and a struct is read through a pointer to the other type. A variable is seen as the type it has here, `(*(T*)&(name))`.
- `Prelude.runtime` is preceded by `static_assert`s that C's types are those of `Target`, so that a mismatch stops the C compiler.
- An array is a C struct with a C array as its one member, so that it can be assigned, passed and returned. A slice is a struct of a pointer and an `unsigned long`. Their tags are made from the type of the elements (`c6_array3_int`, `c6_slice_int`).
- Every pointer to a function has the C type `c6_function`, and a call converts it back to the type of the function. The C types of the parameters are then needed only where it is called, so a pointer can be to a function that takes an abstract type.
- `Aggregates.used` finds every struct, array and slice type a module uses, and puts each after those it has in it by value, as C needs.
- An index calls `c6_index_signed` or `c6_index_unsigned`, and a bound of a slice `c6_slice_end_` or `c6_slice_start_`.
- A string literal is C's, with a cast to a pointer to its elements. One with elements of 16 or 32 bits is `u"\x..."` or `U"\x..."`, with a literal for each unit, as a hexadecimal escape has no end.
- An empty slice literal points to the address `alignof(T)`, which is not null.
- When both operands of an operator fail a check, C decides which one is reported.
- The program's C `main` is generated and calls the root module's, with a slice of `argv` if it takes one.

## Driver

`c6c build` checks the root, then each module that it includes, directly or not, and reports every error. If there are none it writes the C files to a temporary directory, one for each module and one with the runtime, and runs `cc` on them once. The root's ends with C's `main`.

The C is compiled with `C_backend.compiler_flags`: C23, with `_DEFAULT_SOURCE` defined, there and where headers are read (`C_include.dialect`), so that glibc declares what it does for a plain `cc` and not only ISO C. Strict aliasing is off, as the language has no such rule, and so is the contraction of floating expressions.

`c6c run` builds into a temporary directory and runs the program. Its exit status is the program's, or 128 and the signal's number if a signal stops it: 134 for a failed check.
