# C headers

`C_headers.import` gives the module of an `#include` of C headers. libclang does the reading. `Clang` is the binding to it and the only library that knows of it, written with `ctypes`.

- The driver asks `cc` for the directories it looks in, so that the headers are the ones the C compiler would use.
- `-I` directories come before those. The macros of `-D` are `#define` lines before the first header, in what is read and in the C of a module.
- The headers are read as one file that does not exist, in the directory of the including file.
- Every declaration is in the module `Module_id.c`, whichever import it came from. `C_headers.t` keeps the index of each: a function, a variable or a tag by its name, a struct with no tag by the place of its body, or by what it is inside of and which of the types there it is. A macro can declare several in one place.
- What two imports declare differently is an error in the second.
- `C_headers.places` has where each symbol is first declared, and where it is defined if the headers have that, for the language server (`locate`). A macro that is only another name goes to what it names, so `stdout` goes to `__stdoutp` on macOS.

## Types

- A pointer is `T*?` unless it is marked `_Nonnull`.
- libclang gives a parameter the type it is written with, so `parameter` has an array or a function be a pointer.
- A struct is a `Ty.Struct` and a union a `Ty.Union`. Either has a body when each member can be used and is where C puts it with some `#pragma pack`, or none (`packing_of`). `has_layout` works out where that is, bit-fields too, and compares it with what clang says, so any other attribute that moves a member leaves the type with no body. One with no body can still be pointed to (`Elaborate.incomplete`). An anonymous member is a field with no name.
- All imports share the bodies, so a struct that one header only declares is complete for every module read after another header has given its members.
- A pointer to a function takes and returns structs that need not be complete, so a struct can have a pointer to a function that takes the struct itself.
- `Modules.t` keeps tags apart from other names, for `struct m::name`. As in C, one declared inside a struct is in the same scope as the struct, as are the enumerators there. An enum is the integer type that clang gives it (`integer_of_enum`), which is unsigned for one with no negative enumerator and no written type. Its enumerators can have another (`integer_of_enumerator`): those of `enum { A, B }` are `int`, as in C.
- A name whose type is not implemented is in the module as `Not_implemented`, and only a use of it is an error.

## Macros

The macros with no parameters are found in a first reading. A second (`second_reading`) has functions after the headers, each on one line, and what has an error in its line is not valid.

- `void clam_value_0(void) { __auto_type value = (EOF); }` gives the type, and the value of a number or a string. A macro with an error here is no expression and is left out.
- `clam_constant_0` has the macro as the initializer of a `static` variable. A number is a constant only if this is valid, as clang gives a value for `(f(), 3)` too, and the call would be lost.
- `clam_null_0` is valid only for a null pointer constant.
- A macro that is only the name of a function or variable, as `stdout` is, is that function or variable.
- Any other is an `Interface.Expression`. `clam_place_0` is valid if it has an address, and `clam_result_0` if a function can return its value. One that is neither is `Not_implemented`.
- `clam_text_0` has the expansion of the macro as a string. `clam_elsewhere_0` has it again after a `#line` that names another file. If the two differ, as for `__LINE__` and `__FILE__`, the macro depends on where it is used and is `Not_implemented`.
- `clam_outside_0` has the macro outside of any function. One that is an error there, as `__func__` is, is `Not_implemented` too, since it would be the name of a probe.

## Use

The C of a module includes the headers of what it uses (`Core.t` has a `C_include.entity` for each) and names it directly. It declares nothing from a header itself, as that could conflict.

- An `Expression` is written as its expansion and not as the macro's name. Another import can then define that macro differently.
- The checker has an `Expression` be a call, or what the pointer from a call points to, so that it is evaluated once for each use. `Lower` makes it a `Header_expression`.
- A `_Thread_local` variable is an `Expression` too, since its address is not a constant.
- What a header defines as `static` is a symbol for each list of headers.
- When a module uses more than one import, `C_headers.combine` reads their headers together. An error there is the module's, and so is a `static` function or variable that is then defined in another place.

## The binding

`ctypes` generates C, so the C compiler checks each function against clang's header. It does not check the callback of `clang_visitChildren`, which is given structs by value: every field of `CXCursor` must be described, even if it is not read.
