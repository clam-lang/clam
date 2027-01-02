# C headers

A Clam module can include C headers and use what they declare. `C_headers.import` makes a module of them, with a Clam symbol and a Clam type for each declaration.

Clang reads the headers, through its library libclang. The bodies of functions and the macros are not translated: the C that we generate includes the same headers and uses their names.

```
point.h
   |
   |  Clang: reads C
   v
clang's tree of declarations, and what clang says about each macro
   |
   |  C_headers.import
   v
the module `geo`: symbols, types and the values of constants
   |
   |  check, lower, mono, C_backend
   v
C that includes point.h and calls distance(...)
```

## A small header

This is `point.h`. It has a struct, a function, a macro, and a function with a type that Clam does not have yet:

```c
struct point { int x; int y; };
int distance(struct point from, struct point to);
#define LIMIT (3 + 4)
double _Complex rotate(double _Complex z);
```

This program uses it:

```c
// main.clm
module geo = #include "point.h";

int main() {
    struct geo::point origin = { 0, 0 };
    struct geo::point p = { 3, 4 };
    return geo::distance(origin, p) + geo::LIMIT;
}
```

### 1. Find the headers

The driver asks `clang` for the directories that it looks in. So the headers are the ones that the C compiler would use. The directories of `-I` come before those.

### 2. Read the declarations

Clang reads a file that does not exist, with only this in it:

```c
#include "point.h"
```

It is read as if it were in the directory of `main.clm`, so that clang finds `point.h` there. If an import has several headers, they are all in this one file. The result has the declarations, and the names of the macros.

### 3. Ask about the macros

`LIMIT` is only a word that is replaced by a text, and has no type. So clang reads the header a second time, with some lines after it that use the macro. This is the first of them:

```c
void clam_value_0(void) { __auto_type clam_value = (LIMIT); }
```

Clang gives `clam_value` the type `int` and works out that it is 7. "How a macro gets a type", below, has the other lines.

### 4. Make the module

| In the header | In the module `geo` |
|---|---|
| `struct point` | a tag, for a struct with the members `int x` and `int y` |
| `distance` | a function: `int(struct point, struct point)` |
| `LIMIT` | a constant: the `int` 7 |
| `rotate` | `Unusable` |

`rotate` is no error as long as nothing uses it. Otherwise hardly any header of the system could be included. This program uses it:

```c
// bad.clm
module geo = #include "point.h";

int main() {
    geo::rotate(1.0);
    return 0;
}
```

```
error: `rotate`, which uses the C type `_Complex double`, is not implemented yet
    ┌─ bad.clm:5:10
  5 │      geo::rotate(1.0);
    │           ^^^^^^
```

### 5. Use it

These are the last lines of `main` in Core. `LIMIT` is its value, and `distance` is a function of a header:

```
int %2 = header::distance(origin, p);
int %3 = %2 + 7;
return %3;
```

The C includes `point.h` and calls `distance`. "The C that we generate", below, has the details.

## What imports share

### All headers declare one set of names

In a C program, `printf` is one function, however many files include `<stdio.h>`. So every declaration is in one module, `Module_id.c`, whichever import it came from.

A `C_headers.t` has what the imports of one compiled module share. A declaration is known by what makes it the same one in two imports, its key (`Symbol.C_key`), and not by a number. So its symbol is the same in every check, whichever headers were read before it, and what an import declares depends only on its headers:

| Declaration | It is the same one if it has the same |
|---|---|
| a function, a variable | name |
| a struct or a union with a tag | tag |
| a constant | name, type and value |
| a struct with no tag | place of its body, and name that a typedef gives it |
| a struct with no tag, inside another | struct around it, and position there |
| a typedef, the name of a tag such as `struct stat`, a `static` function or variable, or a macro that is evaluated | name and list of headers |

- The place of a body has the path of the file with links followed, as a header can be included by several paths.
- The place alone is not enough, as a macro can declare several structs in one place.
- A struct with no tag keeps its header for messages (`naming_header`). Two headers can each have an `Item`, and the error is then ``expected `<b/item.h>::Item*`, found `<a/item.h>::Item*` ``.
- A function, a variable or a struct with a tag that two imports declare differently is an error in the second. A function that differs only in a `restrict` on a parameter is no error: see "A function has the `restrict` on a parameter that all its declarations have".
- A typedef, an enum or a constant that differs is no error. Each import has its own, so with `typedef int num;` in one header and `typedef long num;` in another, `a::num` is an `int` and `b::num` a `long`.
- A type has no typedef in it, so the symbol of a typedef is only for its name. `stdio::size_t` and `stdlib::size_t` are two symbols of one type. Where both modules are opened with `using module`, `Modules.same_entity` takes the two as one name, as their types agree (`Same_c_type`). With `int` and `long` the name is ambiguous.

### A header is one file, however it is written

```c
module h = #include "inc/item.h";
module again = #include "./inc/../inc/item.h";
```

These are one module, and so is a third one through a symbolic link, as for a `.clm` file. As an argument of a functor they are one argument (`Symbol.Header_id`), also if another module writes the second path.

- A `C_headers.t` keeps the module of each import. The same names from the same directory are not read again, and names that are all in `<...>` are not read again from any directory (`C_include.make`).
- If other names lead to the same files, only the first of the two readings is made, to find that out (`read`). The result is the module of the earlier import. So a `static` variable is one symbol, and the C includes the header once.
- The C of a module includes the header by the path that the module itself wrote, and not by the one of a module that was read before (`as_compiled_module_wrote`). So it does not change when another module writes the path in another way. If it wrote two, that is the first.
- Two files with the same text are two headers.
- The quotes in a header look in the directory of the path that it is found by. A symbolic link can therefore include other files than the header that it leads to. Then the second import is an error, as one header would have two meanings.

The text of a header is hashed into the names of what a functor makes. For a header in the project it is the path from the root of that, and for `<stdio.h>` the absolute path. For `"../lib/item.h"` outside of the project it is the path from the root too, as such a header moves with the project. So the names are the same in every checkout.

### A file knows the bodies of structs that its own headers define

Say `declares.h` has only `struct s;`, and `defines.h` has its members. `struct s` is one type in both imports, as it has one key. Whether a file knows its members depends on the headers that the file reaches, and not on what else was read before it:

```
a.clmi     module h = #include "declares.h";     struct h::s has no body here
b.clmi     module h = #include "defines.h";      struct h::s has one
main.clm   module b = #include "b";              has one: main reaches defines.h
           module a = #include "a";
```

So each import has its own types (`header_module.types`): what its headers declare, and the bodies of the structs that they define. It also has the structs that its headers name and give no body (`header_module.without_body`), `struct s` for `declares.h`.

The driver puts the types of every import in one table with those of the modules of Clam, as a file finds the rest only by their symbols ([check.md](check.md), "A file finds only the types of what it reaches"). The bodies of structs are the exception, so it takes out of the table for a file the body of each struct that the imports it reaches name and none of them gives (`Known_types`):

| Module | Named with no body | Given by what it reaches | Has no body |
| --- | --- | --- | --- |
| `a` | `struct s` | | `struct s` |
| `b` | | `struct s` | |
| `main` | `struct s`, from `a` | `struct s`, by `b` | |

Each module keeps that last column, made from those of the modules that it includes. Most structs in it have no body in any import, as `sqlite3` in `sqlite3.h`, and stay there without a look at what the module reaches. Only for a struct that another import defines does the driver look whether one that the module reaches gives it, and it keeps the answer for each module.

- The body that an import gives is its own reading of the struct. If an earlier import gave one that is not the same, that is a conflict, as before.
- A function or a variable that an earlier import declared too is as that import has it, with its headers, which the C of a module includes for it. Only the `restrict` on a parameter of a function is each import's own, and a file gets the join of those that it reaches (see "A function has the `restrict` on a parameter that all its declarations have").
- `C_headers.t` still keeps what all imports together declare (`readings.interface`), only to find the conflicts. It has the types of imports that failed, so a check never sees it.
- `Header_cache` keeps the types of each import with the rest of a reading, so a check that takes a reading from the cache gets them too.
- Each import has a hash of what it gives (`header_module.digest`), made when clang reads the headers. An artifact of an interface that imports them is kept only while the import gives the same hash ([interface_artifacts.md](interface_artifacts.md)).

### Every import has the same `-D` macros

They are `#define` lines before the first header, both in what clang reads and in the C of a module.

### A language server reads a header once, as long as it does not change

Clang takes about 40 ms for `<stdio.h>`, and the Clam of a small file takes less than one. A language server checks the open files at each change, so it keeps what was read (`C_headers.Cache`), and `clamc` keeps nothing.

What a reading finds depends on the readings before it in the same check: a header can conflict with one before it, and a function that one before it declared is as that one has it. The symbols do not depend on them, as each is known by its key. So the cache does not keep a reading alone: it keeps what a check knows after each list of readings, in the order in which they were done (`Header_cache`).

```
start
  |
  +-- <stdio.h> --------------> what main.clm knows after it
  |     |
  |     +-- <ctype.h> --------> after both
  |
  +-- <stdlib.h> <string.h> --> what table.clm knows after it
```

- What a check knows is one immutable value (`readings` in `c_headers.ml`), so to keep it costs nothing but the value. A check that takes it from the cache has the same as one that reads the headers itself.
- A reading is done again if a file that clang read for it has another time of change, size or inode (`Fs.Stamp`). That includes the headers that a header includes.
- A reading that failed is not kept, nor any after it. A header that was not found can be there at the next check, and nothing that clang read would show that.
- A header that is put in a directory of `-I` before the one where clang found it is not seen. Nothing that clang read changes.
- The cache only grows: each new order of `#include`s adds to it.

## Types

### A pointer can be null unless the header says otherwise

A `T*` of C is a `T*?`. It is a `T*` only if the header marks it ([DESIGN.md](../../DESIGN.md), "A parameter that a C header marks as non-null is a `T*`"). `_Nonnull` is a part of clang's type (`Clang.is_non_null`). The other marks are on the declaration, and libclang gives no value for them, only that there is one. So `Never_null` reads them from the declaration as clang writes it:

```c
// own.h
__attribute__((nonnull(1, 3))) int f(int *a, int *b, int *c);
int g(int *a __attribute__((nonnull)), int *b);
int h(int a[static 2], int *b);
__attribute__((returns_nonnull)) int *i(int *a);
```

```
declaration   Clang.head, and the attributes in it            not null
f             nonnull(1, 3)                                   a, c
g             nonnull, which is also in the head of `a`       a
h             none, and the head of `a` is `int a[static 2]`  a
i             returns_nonnull                                 the result
```

The head of `g` looks as if the mark was about the whole function. So the marks in the heads of the parameters are taken out of those of the function first. Most functions have no mark at all, and for those only the head of the function is written.

Clang does not show an attribute that is in the type of a pointer to a function, so only `_Nonnull` counts there.

### Qualifiers are kept, except `const` and `volatile` on a parameter itself

`const`, `volatile` and `restrict` are as the header has them. A `const` or `volatile` on a parameter itself is not in the type of its function, as in C.

Libclang gives a parameter the type that it is written with. C has an array or a function there be a pointer, so `parameter` in `c_headers.ml` makes one of it.

### The alignment that a typedef gives is a part of the slot

```c
typedef struct desc desc_t __attribute__((aligned(16)));

struct ring { unsigned int count; desc_t *first; };
```

Clang has two answers for a type: with the typedefs in it, 16 for `desc_t`, and without, 8 for the `struct desc` that it is. `alignment` in `c_headers.ml` compares them, for every type that it makes a slot of. So `first` is a pointer to a `More 16` `struct desc`, and `desc_t` itself is a type with that slot.

- **Trap:** the type that a typedef is made of (`Clang.underlying`) is without the attribute of the typedef. That is only in the type of the declaration.
- A struct with no tag is named by its typedef, so what that typedef says is its own alignment (`alignments_of_typedefs`).
- A struct that the header only declares has none.
- An attribute on a member or a variable itself is not in its type. It can only ask for more, and then the address is good for a pointer that promises less.

### A `va_list` is another type on each target

It is what the header of the target says, as `long` is. On arm64 Linux it is a struct, and on x86-64 an array of one struct. C turns the array into a pointer where it is a parameter, and an array parameter of Clam is the whole array:

```c
// log.h
#include <stdarg.h>
int log_all(const char *format, va_list arguments);
int log_at(const char *format, va_list *arguments);
```
```c
module log = #include "log.h";
module stdarg = #include "<stdarg.h>";

int all(const char*? format, stdarg::va_list arguments) {
    return log::log_all(format, arguments);  // arm64: accepted
}                                            // x86-64: error: mismatched types, as `log_all` takes a pointer

int at(const char*? format, stdarg::va_list*? arguments) {
    return log::log_at(format, arguments);   // accepted on both
}
```

So a program for every target goes by a pointer to one. A variable of the type, a member, and a function of a header that takes one and is given as a callback are the same on both too. How a program makes a `va_list` is not decided (SPEC.md, "Unspecified").

### A function has the `restrict` on a parameter that all its declarations have

A `restrict` on a parameter itself is a part of a function type in Clam ([DESIGN.md](../../DESIGN.md), "A function of a C header has the `restrict` that every declaration of it has"). A header can declare a function twice, once with it and once without:

```c
// own.h
int first(int *restrict out, int n);
int first(int *out, int n);
```

Clang gives the second declaration the type of the first, `int (int *restrict, int)`, so the type of a declaration is no help. Each parameter of a declaration still has the type written there, and `Clang.parameters` reads those:

```
declaration   Clang.type_                 Clang.parameters
line 1        int (int *restrict, int)    [int *restrict; int]
line 2        int (int *restrict, int)    [int *; int]
```

`declared_signature` makes the type of each declaration from them, with the `restrict`. `add_value` keeps one value for the name, and `combine` merges each later declaration into it: the two must agree without the `restrict`, or that is a conflict as before, and a parameter keeps the `restrict` only if both have it:

```
after line 1   int(int*? restrict, int)
after line 2   int(int*?, int)
```

A mark that a parameter or the result is not null is the other way round: one declaration that has it is enough, as the caller has to keep what each of them asks for, and can rely on what each of them says.

```
int first(int *p);                            int(int*?)
int first(int *p) __attribute__((nonnull));   int(int*)
together                                      int(int*)
```

This is the same in either order, and costs one comparison of the parameters for each declaration. The code calls these the promises of a function (`without_promises`, `with_promises_of`).

Across imports, a declaration counts only in a file that reaches it, as for the body of a struct. Each import has the promises of its own declarations in its types. For the first declaration in an import of a function that an earlier import declared, `add_value` takes the earlier value, as the symbol and its headers are that one's, with the promises of the new declaration (`combine Later`). `readings.interface` keeps the first, as it only finds conflicts, and those leave out the promises:

```
strict.h      int f(int *restrict out);
plain.h       int f(int *out);

strict.clmi   module h = #include "strict.h";       f is an int(int*? restrict), whichever was read first
plain.clmi    module h = #include "plain.h";        f is an int(int*?)
checked.clmi  module strict = #include "strict";    f is an int(int*? restrict): it reaches only strict.h
main.clm      includes strict, plain and checked    f is an int(int*?)
```

`Known_types` joins the values of all imports with `C_headers.join_types`, which merges them with `combine Both` again. That join is what every file gets for a function whose imports agree. A function that two imports give different promises is contested (`C_headers.promises_agree`), and a file gets it joined over only what it reaches (`Known_types.value_in_reach`). Each module keeps that answer for each contested function that it is asked for, as it does for the bodies of structs. Test cases `types/restrict_in_c_header_sibling_before` and `_after` read `plain.h` before and after `strict.h`, and `checked.clmi` has the `restrict` in both. `types/header_never_null_sibling_before` and `_after` are the same for a mark.

The alternative was the join of all imports of the check for every file. Then `checked.clmi` was accepted or rejected depending on whether a sibling of it that imports `plain.h` was read before it.

A function type that is not the type of a declared function, as in a typedef, a member of a struct or a parameter, is made by `signature`. It keeps the `restrict` on a parameter as it is written, as there is one declaration of it ([DESIGN.md](../../DESIGN.md), "A function type of a C header keeps the `restrict` that it is written with"). Clang shows that `restrict` in such a type, so nothing needs to be read from the declaration there:

```c
// own.h
typedef int (*printer)(const char *restrict format, ...);    // int(const char*? restrict, ...)*?
struct ops { int (*copy)(char *restrict to, const char *restrict from); };
```

A parameter of a declared function can be a pointer to a function, and two declarations can differ in its `restrict` too. `combine` compares them without the `restrict` at any depth, and keeps one there only where both have it, as for the parameters themselves:

```c
// own.h
int twice(int (*f)(char *restrict to));
int twice(int (*f)(char *to));               // twice is an int(int(char*?)*?)
```

An array parameter written `int a[restrict]` loses its `restrict`: libclang shows a parameter as it is written, and for an array that is a type without qualifiers, where the `restrict` is in the brackets, which it does not show. glibc writes `posix_spawn`'s `argv` so.

### The layout of a struct is what clang says

The C uses the struct of the header, so nothing has to compute where its members are. The compiler needs three facts about it, and asks clang for them (`layout_of`, which gives a `C_include.layout`):

```c
struct __attribute__((packed, aligned(4))) both { char c; int i; };
```

| Fact | For `both` | What it is for |
|---|---|---|
| the size | 8 | A type that is too large is an error. |
| the alignment | 4 | The same, for a struct that has a `both` in it. |
| the offsets, in bits | 0 and 8 | `&b.i` is an error, as an `int*` may not point to an odd address. |

The program is checked with these numbers, so the C compiler has to agree. The C says so with a `CLAM_CHECK_LAYOUT(struct both, 8, 4);` for each struct that it looks into.

A struct or a union gets a body only if each of its members can be used and C has a way to write its type. If not, it can still be pointed to. Where a size is needed, `Elaborate.incomplete` gives the error.

A struct with no name is written as `typeof_unqual` of an expression that leads to it (`lib/c_headers/written_types.mli`): `corner` in `struct shape { struct { int x; } corner; };` has the type `typeof_unqual((*(struct shape*)0).corner)`. For an anonymous member there is no such expression. What is in one gets its value by an assignment, so a struct with a `const` in an anonymous member has no body.

A struct is a `Ty.Struct` and a union a `Ty.Union`. An anonymous member is a `Ty.member` with no name.

### A pointer to a function can take a struct that is not complete

So a struct can have a pointer to a function that takes the struct itself:

```c
struct node { int (*visit)(struct node); };
```

### A pointer to a function with an attribute in its type is not implemented

```c
// own.h
void on_error(void (*leave)(void) __attribute__((noreturn)));
```
```c
module own = #include "own.h";

void leave() {}                    // returns

int main() {
    own::on_error(leave);          // error: `on_error`, which uses the C type
    return 0;                      // `void (void) __attribute__((noreturn))`, is not implemented yet
}
```

The `noreturn` is a part of the type in C. The C compiler takes for granted that what is given for `leave` never returns, and a `void()*` of Clam does not say so. With a cast in the C, this program would have undefined behaviour.

- So it is for a typedef of such a pointer, and a struct with such a member has no body.
- A function that is declared `noreturn` itself, as `exit` is, can be called and given as an ordinary `void(int)*`.
- A calling convention is such an attribute too, as in `int (*f)(int) __attribute__((ms_abi))`.

libclang has the attribute only in the text of the type, and there it can belong to a part (`Clang.function_attribute`):

| Type | Its own attribute |
| --- | --- |
| `void (int) __attribute__((noreturn))` | `noreturn` |
| `void (void (*)(int) __attribute__((noreturn)))` | none: the parameter has it |
| `void (*(int) __attribute__((noreturn)))(int)` | `noreturn`, in the middle as the result is a pointer to a function |

So the attributes in the whole text are counted, and those in the texts of the result and the parameters are taken away.

### A function with a calling convention of its own can only be called

```c
// own.h
__attribute__((ms_abi)) int next(int n);
```
```c
module own = #include "own.h";

int main() {
    int(int)* f = own::next;       // error: `next` as a value, with the C type
                                   // `int (int) __attribute__((ms_abi))`, is not implemented yet
    return own::next(1);           // fine: the C compiler knows how to call it
}
```

A call through an `int(int)*` would put the arguments where `next` does not look for them. The type is in `C_include.entity.only_called`. `Check` asks for it where a name is not what is called, and `Matching` where a module with `next` is given for a module type: who uses the result can't know.

### Tags are apart from other names

`struct geo::point` looks among the tags and `geo::point` does not, as in C. `Modules.t` keeps the two apart.

A tag that is declared inside a struct is in the same scope as the struct, and so are the enumerators there. That is also as in C.

### An enum is an integer

It is the integer type that clang gives it (`integer_of_enum`). That is unsigned for one with no negative enumerator and no written type.

The enumerators can have another type (`integer_of_enumerator`): those of `enum { A, B }` are `int`, as in C.

## How a macro gets a type

`#define LIMIT (3 + 4)` says only that a word is replaced by some text. To use `geo::LIMIT`, the checker needs its type, and its value if it is a constant. Finding them means parsing the text as C and checking its types, and clang does that, not us.

Libclang has no call for the type or the value of a macro. The preprocessor has replaced every macro before clang builds a tree, and a definition is listed with only its name and its tokens.

So we write C that uses the macro, have clang read it, and ask about that. Such a piece of C is a **probe**. No probe is ever compiled or run.

### The headers are read twice

```
headers ----------- first reading ---> declarations, and names of macros
                                                         |
                                             probes for each macro
                                                         |
headers + probes -- second reading --> which probes have no error,
                                       and their types and values
```

1. The first reading is of the headers alone. The declarations come from this one, and the names of the macros without parameters (`macros_of`).
2. The second is of the headers with the probes after them, one set for each macro (`with_probes`, `probes_of`). Each probe is a function on a line of its own, so the line of an error says which probe it is in. The tree of this one leaves out the macros (`Clang.macros`): clang would list each use of one in a probe too, and for `<stdio.h>` those are most of what there is to go through.

Some probes have a tree to look at, for a type or a value. For most, all that matters is whether the line has an error. `valid_functions` keeps the probes that have none, as `import.valid`.

A macro whose brackets do not match, as `#define BEGIN {`, does not get these probes, as they would take in every line after them. Neither does one that uses such a macro (`unbalanced`). An empty macro such as `#define _STDIO_H` gets none either (`is_empty_macro`): all of them would be errors. `<math.h>` has hundreds.

### A compile does not ask about a macro that C reserves and nothing names

Nearly all macros of a system header are its own. `<stdio.h>` of glibc has 182 that are not empty and have no parameters, and only 13 of them have a name without a `_` in front. Asking about the rest took a third of the time of `clamc` for a small module.

```c
// sizes.h
#define WIDTH 3      // asked about: any name without a `_` in front
#define _DEPTH 7     // asked about: `main.clm` names it
#define _HEIGHT 5    // skipped
```
```c
// main.clm
module sizes = #include "sizes.h";

int main() {
    return sizes::_DEPTH - 7;
}
```

A macro is only ever looked up by a name that is written in a file of Clam. So the driver gives `C_headers.note_names` the names in each file that it parses, and a reserved macro that is not among them is skipped (`skip_unlikely`).

A file that is read after the header can name one that was skipped: the `.clm` of a module whose functor is applied, or an interface that is included further down. `note_names` then says so, and the driver does the whole check again and asks about every macro (`Driver.start`). That is at most one more time.

- **An editor asks about all of them** (`Every`), as it lists the names of a module, and keeps what it reads for the next check.
- **Only reserved names are skipped.** If every name that `main.clm` does not have was, a module that it includes and that uses `c::stdout` would often have all done again. The names that are not reserved are few.
- **Nothing else can depend on a skipped macro.** One never conflicts with another import: a constant is known by its name and value, and an expression by its name and import. The names of all macros, which the C that we write has to keep away from, are from the first reading.

### An example with an effect

```c
static int ticks;
static int tick(void) { return ++ticks; }
#define SUM (1 + 2)
#define TICK (tick(), 3)
```

The first probe declares a variable whose type is that of its initializer:

```c
void clam_value_0(void) { __auto_type clam_value = (TICK); }
```

It also has `__attribute__((unavailable))`, for a macro that uses a name that the header forbids (see "A name that the header forbids has no symbol").

This is clang's tree for it. The statements around `clam_value`, the conversions, the second pair of parentheses and the name below `CallExpr` are left out:

```
FunctionDecl 'clam_value_0'
  VarDecl 'clam_value'  type 'int'
    ParenExpr
      BinaryOperator ','
        CallExpr 'tick'  type 'int'
        IntegerLiteral   type 'int'
```

`variable_inside` finds the `VarDecl`. Its type is the type of the macro, and `clang_Cursor_Evaluate` gives its value, 3. If the line has an error, as for `#define T int`, the macro is no expression and is left out.

The value is not enough. Clang folds what it can, and to fold `a, b` it needs only `b`. So `TICK` and `SUM` both give 3, and nothing says that a call was skipped.

The second probe asks whether C takes the macro for a constant, which the initializer of a `static` variable must be:

```c
void clam_constant_0(void) { static __auto_type clam_value = (TICK); }
```

```
error: initializer element is not a compile-time constant
```

There is no such error for `SUM`. So `SUM` is the constant 3, and `TICK` is an expression that is evaluated at each use.

### The probes

| Probe, for a macro `M` | What it tells |
|---|---|
| `void clam_value_0(void) { __auto_type clam_value = (M); }` | valid: it is an expression. The type and the value are those of `clam_value`. |
| `void clam_constant_0(void) { static __auto_type clam_value = (M); }` | valid: its value can be used in place of it |
| `void clam_constexpr_0(void) { constexpr typeof((M)) clam_value = (M); }` | valid, and it is a floating number: it can be used where a constant is needed. `(0.0 / 0.0)` is a constant for the probe above, and not for this one (`Interface.usable`). |
| `void clam_null_0(void) { _Generic(1 ? (M) : (int*)0, int*: 0); }` | valid, and it is a `void*` or a `nullptr_t`: it is a null pointer constant |
| `typeof((M))* clam_place_0(void) { return &(M); }` | valid: it has an address, as `errno` does |
| `typeof(((void)0, (M))) clam_result_0(void) { return (M); }` | valid: a function can return its value |
| `void clam_text_0(void) { __auto_type text = CLAM_TEXT_OF(M); }` | the string literal is its expansion |
| `void clam_elsewhere_0(void) { ... }`, the same after `#line 1 "clam-elsewhere.c"` | another expansion than that of `clam_text_0`: it depends on where it is written |
| `void clam_outside_0(typeof((M))* value);` | an error: it means something only inside a function |
| `void clam_defined_M(void);` between `#ifdef M` and `#endif` | there: the headers do not `#undef` it. This is the only one for a macro with parameters or with brackets that do not match. |

`clam_constant_0` alone would nearly do in place of `clam_value_0`: in the headers of the system, the result is the same without the latter. But then a macro with `__func__` in a call is not told from one that is no expression, and its error would not say why.

### A macro that depends on its place is found by comparing

`__LINE__` and `__func__` in a macro would give the line and the name of a probe. Two probes find such macros (`depends_on_place`):

- `clam_elsewhere` is for `__LINE__`, `__FILE__` and `__COUNTER__`. These are gone from an expansion, so two expansions in different places are compared.
- `clam_outside` is for `__func__`. It is no macro and is still in the text, but `-Werror=predefined-identifier-outside-function` makes it an error outside of a function.

**Trap:** `__BASE_FILE__` is not found, as `#line` does not change it.

### What a macro becomes

`macro` takes the first row that fits:

| | Example | What it becomes |
|---|---|---|
| 1. `clam_value` is not valid | `#define T int` | left out |
| 2. it is only the name of a function or a variable | `#define COUNTER ticks` | another name for that |
| 3. it depends on where it is used | `#define HERE __LINE__` | `Unusable` |
| 4. it has a value (`macro_constant`) | `#define SUM (1 + 2)` | a constant |
| 5. `clam_place` is valid | `#define PLACE (*where())` | an `Interface.Expression` that is a place |
| 6. `clam_result` is valid | `#define TICK (tick(), 3)` | an `Interface.Expression` that is a value |
| 7. neither is | | `Unusable` |

- `stdout` on macOS is an example of row 2.
- For a number, row 4 needs a valid `clam_constant` too.
- A `long double` is never a constant, as libclang gives its value as a `double`, which may not have it.

### A macro that is left out does not hide a function

Such a macro, and one that has parameters, is one of the `unusable_macros` of the module, with the reason. `Modules` looks there only when nothing has the name, so that the error can say more than that it was not found.

So it never hides a function of the same name, or makes a name ambiguous. A macro that can be used does hide the function, as in C.

### The calls of libclang

| To | `Clang` | libclang |
|---|---|---|
| read C from memory, as a file that need not exist | `with_unit` | `clang_parseTranslationUnit` with a `CXUnsavedFile`, and `clang_disposeTranslationUnit` once it was read. `CXTranslationUnit_DetailedPreprocessingRecord` has the tree list the macros, and is only asked for in the first reading. |
| list the errors | `errors` | `clang_getNumDiagnostics`, `clang_getDiagnostic`, `clang_getDiagnosticSeverity`, `clang_getDiagnosticSpelling` |
| find the line of an error or a probe | `place` | `clang_getDiagnosticLocation` or `clang_getCursorLocation`, then `clang_getExpansionLocation`. This is the line of the probe and not of the `#define`, and a `#line` does not change it. |
| walk the tree | `declarations`, `children` | `clang_getTranslationUnitCursor`, `clang_visitChildren` |
| tell what a node is, and its name | `kind`, `name` | the `kind` of the `CXCursor`, `clang_getCursorSpelling`. For a string literal this is its text. |
| read what a macro is written as, for its brackets | `tokens` | `clang_getCursorExtent`, `clang_tokenize`, `clang_getTokenSpelling` |
| skip macros with parameters | `is_function_like` | `clang_Cursor_isMacroFunctionLike` |
| print a definition with its macros replaced | `source` | `clang_getCursorPrettyPrinted` |
| get a type | `type_`, `shape` | `clang_getCursorType`, then `clang_getPointeeType` and the like |
| get what a name stands for | `referenced` | `clang_getCursorReferenced` |
| print a definition with its macros replaced | `source` | `clang_getCursorPrettyPrinted` |
| get the value of a variable's initializer | `integer_value`, `floating_value` | `clang_Cursor_Evaluate`, which is null if clang cannot fold it. Then `clang_EvalResult_getKind`, and by the kind `clang_EvalResult_isUnsignedInt` with `clang_EvalResult_getAsUnsigned` or `clang_EvalResult_getAsLongLong`, or `clang_EvalResult_getAsDouble`. |

## The C that we generate

The C of a module includes the headers of what it uses, and names it directly. Core has the list of it: a `C_include.entity` for each. The C declares nothing from a header itself, as that could conflict.

They are in the order of the imports of the module, whatever it uses first, and after them those that only another module imports (`in_order_of_imports`). The order can matter:

```c
// info.h
#pragma once

struct info { long st_mtime; int links; };
```
```c
// main.clm
module info = #include "info.h";
module stat = #include "<sys/stat.h>"; // has `#define st_mtime st_mtim.tv_sec`

int main() {
    struct stat::stat found = {};
    struct info::info kept = { 0, 0 }; // an error if `info.h` came second
    if (stat::stat(c".", &found) == 0) {
        kept.links = (int)found.st_nlink;
    }
    return kept.links > 0 ? 0 : 1;
}
```

Only constants are copied out of a header. With this `own.h`:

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

and this module:

```c
// use.clm
module own = #include "own.h";

int use() {
    own::tick();
    int sum = own::SUM;
    int three = own::TICK;
    own::PLACE = 5;
    own::COUNTER = 1;
    struct own::point p;
    p = own::origin();
    own::move(&p);
    return sum + three;
}
```

each use becomes, with shorter names than the real ones and fewer parentheses:

| Clam | C | Why |
|---|---|---|
| `own::tick()` | `(tick)()` | The parentheses keep a macro `tick(...)` from being used in its place. |
| `own::SUM` | `3` | A constant is its value. |
| `own::TICK` | `int tmp = (TICK);` | An expression is evaluated once for each use. |
| `own::PLACE = 5;` | `int* tmp = &(PLACE); (*tmp) = 5;` | A place is used through its address, also taken once. |
| `own::COUNTER` | `(ticks)` | It is another name for the variable. |
| `struct own::point p;` | `struct point p;` | A struct is the one of the header ([backend.md](backend.md#a-struct-of-a-header-is-the-headers)). |
| `own::move(&p);` | `struct point* tmp = &p; (move)(tmp);` | There is no cast, so the C compiler checks the type. |
| `p = own::origin();` | `struct point tmp = (origin)(); p = tmp;` | A struct is returned as it is. |

### The headers come after `clam.h`

A header in quotes is included by its full path if that exists, and one in angle brackets as it was written:

```c
#include "clam.h"
static const char* clam_file = "use.clm";
# 1 "clam-headers" 1 3
#if __has_include("/home/me/project/own.h")
#include "/home/me/project/own.h"
#else
#include "own.h"
#endif
# 13 "" 2
```

The lines that start with `# 1` and `# 13` have the C compiler take what is between them for a header of the system. It reports no warnings there: only the C made here is ours to fix.

A module that uses only constants of a header does not include it, as nothing in its C names the header. For a struct it is included if the C uses a member or the size.

### An expression is evaluated once for each use

The checker has an `Expression` be a call, or for a place what the pointer from a call points to.

- `Lower` makes a value a `Call` of a `Header_macro`.
- It takes the address of a place, a `Header_variable`, once. That can have an effect, as `where()` can above, so `can_write` in `core_build.ml` counts it as one.
- A `_Thread_local` variable is an `Expression` too, since its address is not a constant.

In the C, an `Expression` is written as the macro's name.

### Headers that are fine alone can conflict

Each import is read alone, but the code of a module becomes one C file, where all of them meet. When a module uses more than one import, `C_headers.check_compatible` reads their headers together. These are errors of the module:

- an error that clang finds there
- a name that then means something else

The driver then looks for two imports that conflict, and for the first use of each in the module (`conflicting_entities`, `Aggregates.first_use`). This is `test/cases/types/header_conflict_structs`:

```c
// a.h
typedef struct { int a; } T;
```
```c
// b.h
typedef struct { char b; } T;
```
```c
// main.clm
module a = #include "a.h";
module b = #include "b.h";

int main() {
    a::T t = { 300 };
    b::T u = { 3 };
    return t.a - u.b;
}
```
```
error: the C headers `a.h` and `b.h` conflict
    ┌─ main.clm:6:10
  5 │      a::T t = { 300 };
    │           ----------- `T` is from `a.h`
  6 │      b::T u = { 3 };
    │           ^^^^^^^^^ `T` is from `b.h`
    = note: b.h:1: typedef redefinition with different types ('struct T' vs 'struct T')
```

It is no error to include both and to use only one.

If a header is only there for a type that another module hides, the reader can do nothing with the name of its struct. The error then names the hidden type (`behind`), as in `test/cases/types/header_conflict_with_hidden_type`: `` `b.h` is behind the type `Hidden`, which `lib` hides``.

### The C includes the headers in the order in which they were read

Whether headers conflict depends on their order. In `test/cases/types/header_conflict_static_body`, `size.h` defines `SIZE` and `room.h` uses it only if it is not defined:

```
main.clm    module size = #include "size.h";     read first
            module room = #include "room.h";     then this one

main.c      #include "size.h"                    so room.h sees SIZE of size.h
            #include "room.h"
```

In the other order `room.h` would be read first and mean what it means alone, and there would be no conflict. So the order is fixed: the imports in the order in which the check read them, and in each, the declarations in the order in which clang read them. `C_headers.in_reading_order` puts what a module uses in that order, before both the check and the C.

- A symbol of C is known by its key and has no order of its own. So the order of the headers is not the order of a map of symbols, which would put them in the order of their names.
- `C_headers` notes the order when a declaration is first read (`read_order`). It is a part of what `Header_cache` keeps.
- A struct can add a header that only another module imports. `C_headers.in_order_of_imports` then puts the imports of the module itself first, and those of other modules after them.

The functors that a module applies are together in another C file, so their headers meet there. The module names none of them itself, so the error is about the applications (`check_headers_of_instances` in the driver). This is `test/cases/types/functor_c_headers_conflict`:

```
error: the C headers that functor applications use conflict
    ┌─ main.clm:6:12
  5 │  module b = u::u(one);
    │             --------- used by this one
  6 │  module c = t::t(one);
    │             ^^^^^^^^^ uses a header that conflicts
    = note: tools.h:2: "UNIT is already defined"
```

For the second, `Header_conflicts` (`lib/c_headers/header_conflicts.ml`) also reads the headers of each import by themselves once more. Both times a value probe of each name that the module uses comes after them. Our C names what it uses in the same way, so what clang finds for the probe is what the C gets:

```c
void clam_value_0(void) { __auto_type clam_value = (fill); }
```

Then it compares the two probes, with all that they use. Take a `room.h` that comes after a header with `#define SIZE 7`:

```c
#ifndef SIZE
#define SIZE 4
#endif
struct room { int cells[SIZE]; };
int fill(struct room* room);
static int area(void) { return SIZE; }
#define AREA (area() + 1)
```

| name | what is compared | alone | together |
|---|---|---|---|
| `fill` | its type, and the members of each struct in that | `int cells[4]` | `int cells[7]` |
| `area` | the text of its body with every macro replaced (`Clang.source`), and what that uses | `return 4;` | `return 7;` |
| `AREA` | the same, for the probe itself | uses the first `area` | uses the second |

Without this, a module would make a `struct room` with 4 cells, and `fill` would write 7.

Types are compared by their structure (`type_parts`) and not by their text, as two headers can declare one function with other names for the same types. A struct that the header only declares is left out, as another header can complete it.

What a header defines as `static` is a symbol for each list of headers, as its meaning can differ from one list to the next.

### A `static` variable or function has a copy in each C file

```c
// counter.h
static int counter = 5;
static int* const at = &counter;
static const int limit = 9;
static const int size = sizeof(counter);
#define NEXT (counter + 1)
static int next(void) { static int n; return ++n; }
static inline int one(void) { return 1; }
```

Each file that includes `counter.h` becomes a C file with its own `counter`. The code of functors is in one more C file, and has another `counter` again. So there is one rule: the code that uses such a name has to be in the C file that the name is from. [DESIGN.md](../../DESIGN.md) has the reasons, under "A `static` variable of a C header is used only in the file that includes it".

`Own_copies` finds what a use of each name leads to, from the tree of the header:

| name | `static` | why |
|---|---|---|
| `counter` | `counter` | it can be assigned to |
| `at` | `counter` | its initializer has the address of `counter` |
| `limit` | none | the value of each copy is 9 |
| `size` | none | the operand of `sizeof` is not evaluated |
| `NEXT` | `counter` | the value probe of the macro names it |
| `next` | `next` | it is `static` and not `inline` |
| `one` | none | it is `inline` |

It is a part of the `C_include.entity`, so it goes with the name through every phase. `Static_of_header.other_copy` is the rule, and gets who uses the name. Three places ask it:

1. `Interface.check_static_arguments`: what the module type of a parameter asks for, also in what a functor of the argument makes. It is an error also if the body does not use it.
2. `Check` (`report_other_copy`): a name in a function or an initializer. In a file, it is an error if another file includes the header. In the body of a functor, it always is. If `coll.clmi` declares the functor and `coll.clm` has its body, this is reported in `coll.clm`, once, also when the body is read for an application in another file.
3. `Interface.check_static_definitions`: a module or a functor that the `.clmi` declares, where the `.clm` defines it. `main.c` would have a copy of it, and `lib.c` another.

The name can be one of a module with a module type, and then its `value` says nothing of a header:

```c
module own : Counts = h;

module holding(elem : Any) {
    module inner : Counts = h;
}

module a = holding(ints);
```

`Real_values` goes from `a::inner::counter` to the `inner::counter` of `holding`, and from there to `h::counter`. It has what the interfaces show, and no more. That is enough: if `lib.clmi` has `module s : Counts;`, the third place has looked at what `lib.clm` makes of it. So `Mono`, which sees the whole program, has nothing left to find.

A name of a parameter is not followed to the argument, as the first place reports that.

The headers are read once for the whole program, so `h::counter` in `main` and `lib::h::counter` are one symbol. To tell them apart, `Modules` puts the file with the `#include` in each symbol of a header (`Symbol.include_by`, in `included_here`). An alias, a `using` and `Real_values` pass the symbol on, and so they keep the file. Two symbols are still compared without it, as `lib::h::size_t` and `h::size_t` are one type. Two modules of a header are compared by its files (`Module_contents.same_module`), so `h` and `lib::h` are one module.

**Trap:** a `Symbol.Map` finds an entry with either of the two, and the key that it has can be the other one. So take the symbol from the path or from `Real_values`, and never from a key. When two `using`s bring in the same name from two files, `Module_contents.entity_of_another_file` chooses the one that is an error. `module_of_another_file` does the same for the module of a header.

The copies of `limit` have one value and two addresses, so `&h::limit` in a functor is not `&h::limit` in the module. C has that between two files too, and it is accepted.

A function goes by its declarations alone, and is not looked into. They are put together by name (`Own_copies.create`): the first says whether it is `static`, and any of them can say `inline`.

## A name that the header forbids has no symbol

```c
// old.h
__attribute__((unavailable("use `next`"))) int before(int n);
__attribute__((error("too wide"))) int wide(int n);
__attribute__((warning("careful"))) int reset(int n);
#define FORMER before(1)
```

| Name | Entry | Found by |
| --- | --- | --- |
| `before` | `Unusable (Forbidden { mark = Marked_unavailable; text = "use `next`"; ... })` | `Clang.unavailable` |
| `wide` | `Unusable (Forbidden { mark = Marked_error; text = "too wide"; ... })` | `Call_marks` |
| `FORMER` | `Unusable (Macro_with_forbidden ...)`, with what `before` has | `forbidden_inside` |
| `reset` | `Known`, with the `call_warning` "careful" in its `C_include.entity` | `Call_marks` |

An `Unusable` name is an error where something uses it (`Path_lookup`, `Name_matching`), and C that names `before` is never written. Clang has an error for that, which would be a mistake of the compiler by then.

`Call_marks` finds `warning` and `error` in the declaration as clang writes it, since libclang has no function for them. Each can be on any declaration of the function, so they are put together by name.

Clang does not escape the quotes in the text of an attribute. So `deprecated("was __attribute__((error(\"x\"))) before")` has what looks like the mark `error` in it. `Call_marks.attributes` tells them apart: an attribute has to be closed before the next one starts.

Clang has an error for the use of an `unavailable` name, also in the probe of a macro (see "How a macro gets a type"). The value probe is in a function that is `unavailable` itself, where such a use is allowed. So the probe can be read, and `forbidden_inside` finds `before` in it.

The warning for `reset` is given once there is Core, by `Marked_calls` in `lib/c_warnings`. A functor is applied there, so a call of `by::reset` in its body is found too.

## For the language server

`C_headers.places` has where each symbol is first declared, and where it is defined if the headers have that (`record_place`). A macro that is only another name goes to what it names, so `stdout` goes to `__stdoutp` on macOS.

## The binding to libclang

`Clang` (`lib/clang`) is the only library that knows of libclang. It is written with `ctypes`, which generates C, so the C compiler checks each function against clang's header.

**Trap:** it does not check the callback of `clang_visitChildren`, which is given structs by value. Every field of `CXCursor` must be described, even if it is not read.

### What clang keeps for the headers is freed once they are read

What clang keeps for a file is a translation unit, which `Clang` calls a `unit_`. That of `<stdio.h>` is some megabytes, and the language server reads the headers again for each edit. So `Clang.with_unit` parses a file, passes the unit to a function, and frees it when that returns or raises:

```ocaml
with_unit ~args ~path "struct point { int x; int y; };" (fun unit_ ->
    List.map name (declarations unit_))
```

A cursor or a type of a unit that was freed would point to memory that is something else by now. The types rule that out. A cursor is a `'unit cursor`, and the function has to be a `'unit. 'unit unit_ -> 'a`, which works for any unit and so cannot have `'unit` in its result. Without the `List.map name` above, the program does not compile. The types also keep the cursors of two units apart, as where `Header_conflicts` compares them. Only a function or a lazy value could still carry a cursor out unseen, and nothing here returns one.

So each import ends with nothing of clang's: `C_headers.t` has symbols, types, places and texts. The two readings of an import are nested, as a macro needs the cursor of its definition from the first and that of its probe from the second:

```
first reading  ------------------------------------->  freed
      macros of it   second reading  ---->  freed
```

`test/clang_units` counts the units that are parsed and freed, for programs that are accepted and rejected, and in the language server.

## Where to look

1. `lib/c_headers/c_headers.mli`: what an import gives, and the errors.
2. `lib/clang/clang.mli`: the tree that clang gives.
3. `lib/c_headers/c_headers.ml`: `read` does one import from start to end, `probes_of` writes the probes, and `macro` decides what a macro becomes.
4. `lib/c_headers/header_conflicts.ml`: `check` compares what the headers mean alone and together.
5. `lib/c_include/c_include.mli`: how the C includes the headers.
