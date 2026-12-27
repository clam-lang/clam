# C headers

`C_headers.import` gives the module of an `#include` of C headers. libclang does the reading. `Clang` is the binding to it and the only library that knows of it, written with `ctypes`.

- The driver asks `cc` for the directories it looks in, so that the headers are the ones the C compiler would use.
- `-I` directories come before those. The macros of `-D` are `#define` lines before the first header, in what is read and in the C of a module.
- The headers are read as one file that does not exist, in the directory of the including file. Those of an import with the same names and directory as an earlier one are not read again: `C_headers.t` keeps the module of each. So a module that includes many others, each with the same headers, reads them once.
- Every declaration is in the module `Module_id.c`, whichever import it came from. `C_headers.t` keeps the index of each: a function, a variable or a tag by its name, a typedef by its name and its type, a struct with no tag by the place of its body, or by what it is inside of and which of the types there it is. A macro can declare several in one place. The place has the path of the file with links followed, as a header can be included by several paths.
- What two imports declare differently is an error in the second.
- `C_headers.places` has where each symbol is first declared, and where it is defined if the headers have that, for the language server (`locate`). A macro that is only another name goes to what it names, so `stdout` goes to `__stdoutp` on macOS.

## Types

- A pointer is `T*?` unless it is marked `_Nonnull`.
- `const`, `volatile` and `restrict` are kept as the header has them (`qualifiers`). Those of a parameter itself are not in the type of its function, so `char *restrict` in `strcpy` takes any `char*?`.
- libclang gives a parameter the type it is written with, so `parameter` has an array or a function be a pointer.
- A struct is a `Ty.Struct` and a union a `Ty.Union`. Either has a body when each member can be used and is where C puts it with some `#pragma pack`, or none (`packing_of`). `has_layout` works out where that is, bit-fields too, and compares it with what clang says, so any other attribute that moves a member leaves the type with no body. One with no body can still be pointed to (`Elaborate.incomplete`). An anonymous member is a `Ty.member` with no name.
- All imports share the bodies, so a struct that one header only declares is complete for every module read after another header has given its members.
- A pointer to a function takes and returns structs that need not be complete, so a struct can have a pointer to a function that takes the struct itself.
- `Modules.t` keeps tags apart from other names, for `struct m::name`. As in C, one declared inside a struct is in the same scope as the struct, as are the enumerators there. An enum is the integer type that clang gives it (`integer_of_enum`), which is unsigned for one with no negative enumerator and no written type. Its enumerators can have another (`integer_of_enumerator`): those of `enum { A, B }` are `int`, as in C.
- A name whose type is not implemented is in the module as `Not_implemented`, and only a use of it is an error.

## Macros

`#define LIMIT (3 + 4)` says only that a word is replaced by some text. To use `own::LIMIT`, the checker needs its type, and its value if it is a constant. Finding them means parsing the text as C and checking its types, and clang does that, not us.

libclang has no call for the type or the value of a macro. The preprocessor has replaced every macro before clang builds a tree, and a definition is listed with only its name and its tokens. So we write C that uses the macro, have clang read it, and ask about that. Such a piece of C is a **probe**. No probe is ever compiled or run.

### The two readings

1. `import` reads the headers alone. Their declarations come from this one, and the names of the macros without parameters (`macros_of`). A macro whose brackets do not match, as `#define BEGIN {`, has no probes, and neither has one that uses such a macro (`unbalanced`), as they would take in every line after them.
2. `second_reading` reads the headers again with the probes after them (`probes_of`), one set for each macro. Each probe is a function on a line of its own.

A probe answers in one of two ways. Some have a tree to look at, for a type or a value. For most, all that matters is whether the line has an error. `valid_functions` keeps the probes that have none, as `import.valid`.

### An example

```c
static int tick(void) { return ++ticks; }
#define SUM (1 + 2)
#define TICK (tick(), 3)
```

The first probe declares a variable whose type is that of its initializer:

```c
void clam_value_0(void) { __auto_type value = (TICK); }
```

Clang gives this tree:

```
FunctionDecl 'clam_value_0'
  VarDecl 'value'  type 'int'
    ParenExpr
      BinaryOperator ','
        CallExpr 'tick'  type 'int'
        IntegerLiteral   type 'int'
```

`variable_inside` finds the `VarDecl`. Its type is the type of the macro, and `clang_Cursor_Evaluate` gives its value, 3. If the line has an error, as for `#define T int`, the macro is no expression and is left out.

The value is not enough. Clang folds what it can, and to fold `a, b` it needs only `b`, so `TICK` and `SUM` both give 3 and nothing says that a call was skipped. The second probe asks whether C takes the macro for a constant, which the initializer of a `static` variable must be:

```c
void clam_constant_0(void) { static __auto_type value = (TICK); }
```

This is an error for `TICK` and not for `SUM`. So `SUM` is the constant 3, and `TICK` is an expression that is evaluated at each use.

### The probes

| Probe, for a macro `M` | What it tells |
|---|---|
| `void clam_value_0(void) { __auto_type value = (M); }` | valid: it is an expression. The type and the value are those of `value`. |
| `void clam_constant_0(void) { static __auto_type value = (M); }` | valid: its value can be used in place of it |
| `void clam_null_0(void) { _Generic(1 ? (M) : (int*)0, int*: 0); }` | valid, and it is a `void*` or a `nullptr_t`: it is a null pointer constant |
| `typeof((M))* clam_place_0(void) { return &(M); }` | valid: it has an address, as `errno` does |
| `typeof(((void)0, (M))) clam_result_0(void) { return (M); }` | valid: a function can return its value |
| `void clam_text_0(void) { __auto_type text = CLAM_TEXT_OF(M); }` | the string literal is its expansion |
| `void clam_elsewhere_0(void) { ... }`, the same after `#line 1 "clam-elsewhere.c"` | another expansion than that of `clam_text_0`: it depends on where it is written |
| `void clam_outside_0(typeof((M))* value);` | an error: it means something only inside a function |
| `void clam_defined_M(void);` between `#ifdef M` and `#endif` | there: the headers do not `#undef` it. This is the only one for a macro with parameters or with brackets that do not match. |

`clam_elsewhere` and `clam_outside` are for `__LINE__` and `__func__`, which would give the line and the name of a probe. `__LINE__`, `__FILE__` and `__COUNTER__` are gone from an expansion, so two expansions in different places are compared. `__func__` is no macro and is still in the text, but `-Werror=predefined-identifier-outside-function` makes it an error outside of a function. `__BASE_FILE__` is not found, as `#line` does not change it.

`clam_constant_0` alone would nearly do in place of `clam_value_0`: in the headers of the system, the result is the same without the second. But then a macro with `__func__` in a call is not told from one that is no expression, and its error would not say why.

### What a macro becomes

`macro` decides, in this order:

1. `clam_value` is not valid: it is left out.
2. The initializer is only the name of a function or a variable, as for `stdout` on macOS: it is another name for that.
3. It depends on where it is used (`depends_on_place`): `Not_implemented`.
4. It has a value (`macro_constant`): a constant. For a number, `clam_constant` must be valid too.
5. Otherwise it is an `Interface.Expression` (`macro_expression`): a place if `clam_place` is valid, a value if `clam_result` is, and `Not_implemented` if neither is.

A macro that is left out, or that has parameters, is one of the `unusable_macros` of the module, with the reason. `Modules` looks there only when nothing has the name, so that the error can say more than that it was not found. Such a macro never hides a function of the same name, or makes a name ambiguous.

### The calls of libclang

| To | `Clang` | libclang |
|---|---|---|
| read C from memory, as a file that need not exist | `parse` | `clang_parseTranslationUnit` with a `CXUnsavedFile`. `CXTranslationUnit_DetailedPreprocessingRecord` has the tree list the definitions of macros. |
| list the errors | `errors` | `clang_getNumDiagnostics`, `clang_getDiagnostic`, `clang_getDiagnosticSeverity`, `clang_getDiagnosticSpelling` |
| find the line of an error or a probe | `place` | `clang_getDiagnosticLocation` or `clang_getCursorLocation`, then `clang_getExpansionLocation`. This is the line of the probe and not of the `#define`, and a `#line` does not change it. |
| walk the tree | `declarations`, `children` | `clang_getTranslationUnitCursor`, `clang_visitChildren` |
| tell what a node is, and its name | `kind`, `name` | the `kind` of the `CXCursor`, `clang_getCursorSpelling`. For a string literal this is its text. |
| read what a macro is written as, for its brackets | `tokens` | `clang_getCursorExtent`, `clang_tokenize`, `clang_getTokenSpelling` |
| skip macros with parameters | `is_function_like` | `clang_Cursor_isMacroFunctionLike` |
| get a type | `type_`, `shape` | `clang_getCursorType`, then `clang_getPointeeType` and the like |
| get what a name stands for | `referenced` | `clang_getCursorReferenced` |
| get the value of a variable's initializer | `integer_value`, `floating_value` | `clang_Cursor_Evaluate`, which is null if clang cannot fold it. Then `clang_EvalResult_getKind`, and by the kind `clang_EvalResult_isUnsignedInt` with `clang_EvalResult_getAsUnsigned` or `clang_EvalResult_getAsLongLong`, or `clang_EvalResult_getAsDouble`. |

## Use

The C of a module includes the headers of what it uses (`Core.t` has a `C_include.entity` for each) and names it directly. It declares nothing from a header itself, as that could conflict.

- An `Expression` is written as the macro's name. Its expansion, and where the `static` functions and variables in it are defined, are only kept to compare (`C_include.meaning`).
- The checker has an `Expression` be a call, or what the pointer from a call points to, so that it is evaluated once for each use. `Lower` makes a value a `Call` of a `Header_macro`, and takes the address of a place, a `Header_variable`, once. As that can have an effect, `Core_build.can_write` counts it as one.
- A `_Thread_local` variable is an `Expression` too, since its address is not a constant.
- What a header defines as `static` is a symbol for each list of headers.
- When a module uses more than one import, `C_headers.combine` reads their headers together. An error there is the module's, and so is a `static` function or variable that is then defined in another place, or a macro that then has another expansion, or one that uses such a `static` (`changed`).

### The C that we generate

The bodies of functions and the macros of a header are not translated. The generated C includes the header, and only constants and the layouts of structs are copied out of it. With this header:

```c
static int ticks;
static inline int tick(void) { return ++ticks; }
int* where(void);
struct point { int x; int y; };
struct point origin(void);
void move(struct point* p);
#define SUM (1 + 2)
#define TICK (tick(), 3)
#define PLACE (*where())
#define COUNTER ticks
```

each use becomes, with shorter names than the real ones:

| Clam | C | Why |
|---|---|---|
| `own::tick()` | `(tick)()` | The parentheses keep a macro `tick(...)` from being used in its place. |
| `own::SUM` | `3` | A constant is its value. |
| `own::TICK` | `int tmp = (TICK);` | An expression is evaluated once for each use. |
| `own::PLACE = 5;` | `int* tmp = &(*(int*)&(PLACE)); (*tmp) = 5;` | A place is used through its address, also taken once. |
| `own::COUNTER` | `(*(int*)&(ticks))` | It is another name for the variable. |
| `struct own::point p;` | `struct clam_point p;` | A struct of our own with the same layout, as an array in it is a value in Clam. |
| `own::move(&p);` | `(move)((void*)(&p));` | The two structs are different types in C, so a pointer is cast. |
| `p = own::origin();` | `p = *(struct clam_point*)(typeof((origin)())[1]){(origin)()};` | A struct passed or returned by value is read through a pointer to the other type. |

The header is included after `clam.h`. One in quotes is included by its full path if that exists, and one in angle brackets as it was written:

```c
#include "clam.h"
#if __has_include("/home/me/project/own.h")
#include "/home/me/project/own.h"
#else
#include "own.h"
#endif
```

A module that uses only constants and types of a header does not include it, as nothing in its C names the header.

## The binding

`ctypes` generates C, so the C compiler checks each function against clang's header. It does not check the callback of `clang_visitChildren`, which is given structs by value: every field of `CXCursor` must be described, even if it is not read.
