# C headers

`C_headers.import` gives the module of an `#include` of C headers. libclang does the reading. `Clang` is the binding to it and the only library that knows of it, written with `ctypes`.

- The driver asks `cc` for the directories it looks in, so that the headers are the ones the C compiler would use.
- The headers are read as one file that does not exist, in the directory of the including file.
- Every declaration is in the module `Module_id.c`, whichever import it came from. `C_headers.t` keeps the index of each: a function, a variable or a tag by its name, a struct with no tag by the place of its body, or by what it is inside of and which of the types there it is. A macro can declare several in one place.
- What two imports declare differently is an error in the second.

## Types

- A pointer is `T*?` unless it is marked `_Nonnull`.
- libclang gives a parameter the type it is written with, so `parameter` has an array or a function be a pointer.
- A struct is a `Ty.Struct` and a union a `Ty.Union`. Either has a body when each member can be used and is where C puts it with some `#pragma pack`, or none (`packing_of`). `has_layout` works out where that is, bit-fields too, and compares it with what clang says, so any other attribute that moves a member leaves the type with no body. One with no body can still be pointed to (`Elaborate.incomplete`). An anonymous member is a field with no name.
- All imports share the bodies, so a struct that one header only declares is complete for every module read after another header has given its members.
- A pointer to a function takes and returns structs that need not be complete, so a struct can have a pointer to a function that takes the struct itself.
- `Modules.t` keeps tags apart from other names, for `struct m::name`. As in C, one declared inside a struct is in the same scope as the struct, as are the enumerators there. An enum is the integer type that `integer_of_enum` gives.
- A name whose type is not implemented is in the module as `Not_implemented`, and only a use of it is an error.

## Macros

The macros with no parameters are found in a first reading. A second has a function for each after the headers, `void c6_macro_0(void) { __auto_type value = (EOF); }`, and clang evaluates the variable. A macro with an error in its line is no expression and is left out. One that is only the name of a function or variable, as `stdout` is, is that function or variable.

## The binding

`ctypes` generates C, so the C compiler checks each function against clang's header. It does not check the callback of `clang_visitChildren`, which is given structs by value: every field of `CXCursor` must be described, even if it is not read.
