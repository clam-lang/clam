# C backend and driver

## C backend

`C_backend.emit` writes a module as C23 for a debug build. The other two modes are not implemented. `test/cases/codegen/` has a small module for each feature, with the Core and the C that it becomes beside it.

- Types and expressions become a tree of C, `C_ast`, which `C_print` writes. An operator or a cast is always in parentheses there, so an expression means the same wherever it is put, and nothing that makes a tree has to think of precedence. What can be in braces is an `init` and not an `expr`, as in C. C that is copied from a header is only in `Header_name`, `Header_text` and `Typeof_header`. Statements and declarations have no tree: `C_backend` writes them, with the expressions in them.
- A name in a module becomes `clam_<module>_<hash>_<name>`, where the hash is of the absolute path of the module's file. The C therefore differs between checkouts. What the program declares `extern` is `clam_extern_<name>`, linked to the symbol by an `__asm__` label, as a header in the same file can declare it too. A struct's tag ends in its own name, `clam_<module>_<hash>_Pair` (`Tags`). Another struct of that name in the module, as a function can declare one, has its number before the name, `2_Pair`, and one with no name has only a number. The structs are counted in the order of their bodies, those of the interface first, and a module has all of the structs of an interface it includes, so every module gives a struct the same tag. The offset of a body is not in its tag, as a comment would then change the C of other modules. A member is known by its index.
- Arithmetic that is checked calls a function such as `clam_add_int`, one for each operator and integer type, defined in `clam.h` (`Prelude.header`), which every file includes. It calls `clam_fail` when the check fails, which is in a file of its own (`Prelude.runtime`). Each call of a checking function has the line and column of the operator, and `clam_file`, which `clam.h` declares and each file gives a value, names the source.
- Arithmetic on every integer type goes through these functions, except `&`, `|` and `^`. `Check` has promoted the operands, so there are none for a type narrower than `int`. Unsigned ones wrap. The count of a shift can have another type, and is passed as an `unsigned long long`.
- The place of a `Read_volatile` or a `Write_volatile` is written as an lvalue of a `volatile` type, `CLAM_VOLATILE(x)`, which `clam.h` defines as `*(volatile typeof(x)*)&x`. C23 makes any access through one a volatile access, so nothing is declared `volatile`.
- A read of a bit-field is cast to the member's own type (`read`), as C may read it as an `int`.
- Floating arithmetic is C's own operators. A floating constant is written in hexadecimal, which is exact, and an infinity or a NaN as a call of a compiler's builtin.
- A floating number becomes an integer after a check that it is between two `double`s, or two `long double`s if it is one, the nearest on each side that do not fit (`Floating.truncatable`), since the largest `long` is not a `double`.
- The headers of what a module uses are included after `clam.h`, and what they declare is called by its name. A struct from a header has a type of its own here, with the same layout, because an array in it is a value. A pointer to one is cast where it is passed or returned, and a struct is read through a pointer to the other type. A variable is seen as the type it has here, `(*((T*)(&(name))))`.
- `Prelude.runtime` is preceded by `static_assert`s that C's types are those of `Target`, so that a mismatch stops the C compiler.
- An array is a C struct with a C array as its one member, so that it can be assigned, passed and returned. A slice is a struct of a pointer and an `unsigned long`. Their tags are made from the type of the elements (`clam_array3_int`, `clam_slice_int`).
- A `Labeled` block is its statements and then its label, with no braces, so a `switch` with thousands of cases does not nest. Clang takes no more than 2048 brackets inside one another. An `If` that is all of an `else` is written `else if`, for the same reason.
- Every pointer to a function has the C type `clam_function`, and a call converts it back to the type of the function. The C types of the parameters are then needed only where it is called, so a pointer can be to a function that takes an abstract type. The tag of an array or a slice of them has the whole type in it, as `clam_array2_function2_int_int_int`, as Core has a type for each.
- A struct and a union are what they are in C, and an enum union is a struct of its tag and an unnamed union of the payloads. `Tags` has the kind of each beside its name, and an array or a slice of one has the kind in its own, as `clam_slice_enum_union_<module>_<hash>_Shape`. A union that a header only declares is a `struct` here, as Core does not say which it is.
- `void` is C's as a result and behind a pointer. A stored one, as the payload of a case, is the empty struct `clam_void`, which has size 0 in clang and GCC. What a `void*` points to is read and written as one too.
- An abstract type is an incomplete struct named after it, `struct clam_<module>_<hash>_Stack`, whatever it is in its own module. C lets a function that takes or returns one be declared and pointed to.
- What a module's variable starts as is written without the types in front of its braces (`without_types`), as `(struct P){1, 2}` is not a constant in C. A `Core.Unnamed` variable is `static`, as nothing outside of the module names it.
- `Aggregates.used` finds every struct, array and slice type a module uses, and puts each after those it has in it by value, as C needs.
- An index calls `clam_index_signed` or `clam_index_unsigned`, and a bound of a slice `clam_slice_end_` or `clam_slice_start_`.
- A string literal is C's, with a cast to a pointer to its elements. One with elements of 16 or 32 bits is `u"\x..."` or `U"\x..."`, with a literal for each unit, as a hexadecimal escape has no end.
- An empty slice literal points to the address `alignof(T)`, which is not null.
- When both operands of an operator fail a check, C decides which one is reported.
- The program's C `main` is generated and calls the root module's, with a slice of `argv` if it takes one.

## Driver

`Driver.compile` checks one module and gives its C, which for the program's root ends with C's `main`. `Driver.runtime` is the C that a program needs once, and `Driver.header` is `clam.h`, which both include. Nothing here runs the C compiler, except to ask where it looks for headers.

The C must be compiled with `C_backend.compiler_flags`: C23, with `_DEFAULT_SOURCE` defined, there and where headers are read (`C_include.dialect`), so that glibc declares what it does for a plain `cc` and not only ISO C. Strict aliasing is off, as the language has no such rule, and so is the contraction of floating expressions.
