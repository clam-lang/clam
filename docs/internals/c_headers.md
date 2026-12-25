# C headers

`C_headers.import` gives the module of an `#include` of C headers. libclang does the reading. `Clang` is the binding to it and the only library that knows of it, written with `ctypes`.

- The driver asks `cc` for the directories it looks in, so that the headers are the ones the C compiler would use.
- `-I` directories come before those. The macros of `-D` are `#define` lines before the first header, in what is read and in the wrappers.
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

The macros with no parameters are found in a first reading. A second (`second_reading`) has functions after the headers, each on one line, and what has an error in its line is not valid.

- `void c6_value_0(void) { __auto_type value = (EOF); }` gives the type, and the value of a number or a string. A macro with an error here is no expression and is left out.
- `c6_null_0` is valid only for a null pointer constant.
- A macro that is only the name of a function or variable, as `stdout` is, is that function or variable.
- Any other is an `Interface.Expression`, reached by a wrapper.

## Wrappers

What has no symbol to link against is reached by a function in C, a `C_wrapper.t`: `typeof((errno))* c6_..._errno(void) { return &(errno); }`. There is one kind for a macro that has an address, one for a macro that is only a value, and one that calls a function which its header defines or gives another symbol. A variable that is `static`, renamed or `_Thread_local` is reached as a macro with an address is.

- The code of every wrapper is in the second reading, and only a valid one is used, so the C compiler has no errors to give later.
- The checker has an `Expression` be a call, or what the pointer from a call points to. Nothing after it knows of macros.
- `Core.t` has the wrappers that a module uses. The driver writes one C file for each list of headers, which has those and nothing else.
- The symbol has a digest of the headers and the code in it, so it does not depend on what else is imported.

## The binding

`ctypes` generates C, so the C compiler checks each function against clang's header. It does not check the callback of `clang_visitChildren`, which is given structs by value: every field of `CXCursor` must be described, even if it is not read.
