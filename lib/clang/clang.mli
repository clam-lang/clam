(** Reads C with libclang, clang's stable C interface.

    This is the only library that knows of libclang. {!C_headers} uses it to
    learn what a header declares, and {!C_warnings} to find what is suspicious
    in the C that we generate.

    {1 A walkthrough}

    Take this text, parsed as the file `point.h`:

    {v
    struct point { int x; int y; };
    int area(struct point* p);
    #define LIMIT 10
    v}

    [parse] reads it into a {!unit_}. That is a tree, and a {!cursor} is a node
    of it. [declarations] gives the cursors at the top, and [children] those
    below one:

    {v
    the unit
      |
      +-- Macro     name "LIMIT"     tokens: LIMIT  10
      |
      +-- Struct    name "point"
      |     |
      |     +-- Field  name "x"      type_: int    offset: 0 bits
      |     +-- Field  name "y"      type_: int    offset: 32 bits
      |
      +-- Function  name "area"      type_: a function's
    v}

    The macros come first, wherever they are written.

    A {!ty} is a type, and [shape] takes it apart by one step. This is how the
    type of `area` is read:

    {v
    shape (type_ area)     Function_type
    signature              result: int    params: struct point*
    shape (the parameter)  Pointer to struct point
    shape (the pointee)    Record of the cursor of struct point
    v}

    A unit is freed only by {!dispose}. Until then, everything read from it can
    be used. *)

type unit_
(** A C file and all that it includes, parsed. *)

type cursor
(** A node of the tree: a declaration, an expression or the definition of a
    macro. *)

type ty
(** A C type, as it is written: with its typedefs, `const` and the like. *)

val parse :
  ?others:(Path.t * string) list ->
  args:string list ->
  path:Path.t ->
  string ->
  unit_ option
(** [parse ?others ~args ~path text] parses [text] as if it were the file at
    [path], which need not exist. [args] are options as on clang's command line.

    [others] are more files that need not exist, each a path and its text, which
    [text] can include. The result is [None] when clang gives nothing at all.
    For C with a mistake in it there still is a unit, and {!errors} has the
    mistake. *)

val dispose : unit_ -> unit
(** [dispose unit_] frees [unit_]. No {!cursor} or {!ty} of it can be used
    afterwards, nor [unit_] itself. Strings, places and warnings still can.

    {!C_headers} keeps cursors, and so never calls this. The memory matters to a
    process that compiles many modules, as the benchmarks do. *)

type place = {
  file : Path.t option;
      (** [None] for what is in no file, such as a macro that clang defines
          itself *)
  line : int;  (** from 1 *)
  offset : int;  (** in bytes from the start of the file *)
}
(** Where something is. For what comes from a macro, this is where the macro is
    used and not where it is defined. A `#line` does not change it. *)

type error = { message : string; place : place }

val errors : unit_ -> error list
(** [errors unit_] is what clang rejects in the file and in what it includes. *)

type warning = {
  message : string;
  flag : string;  (** the option that turns it on, such as [-Wformat] *)
  place : place;
}

val warnings : unit_ -> warning list
(** [warnings unit_] is what clang warns about. Which warnings there are depends
    on the [args] of {!parse}. One that an option such as [-Werror=format] makes
    an error is in {!errors} and not here. *)

val files : unit_ -> Path.t list
(** [files unit_] is every file that was read, with the one that was parsed. *)

val included : unit_ -> Path.t list
(** [included unit_] is the files that the parsed one includes itself, in order,
    and not those that these include in turn. *)

(** {1 Declarations} *)

(** What a cursor is. Only the kinds that something in the compiler asks for are
    told apart. *)
type kind =
  | Function
  | Variable
  | Typedef
  | Struct
  | Union
  | Enum
  | Enumerator
  | Field
  | Macro  (** the definition of one, not a use *)
  | Reference
      (** an expression that is the name of something, as `ticks` in `ticks + 1`
      *)
  | Type_reference
      (** the name of a typedef or a tag in a type, as `Point` in `Point p;` *)
  | Wrapper
      (** parentheses, or a conversion that is not written, such as that of an
          array to a pointer *)
  | Asm_label
      (** the name that the linker knows a declaration by, as `asm("g")` after
          `int f(void)` *)
  | String_literal
      (** Its name is its text, in quotes and with the escapes of C. Literals
          side by side are one: `"ab" "c"` has the name ["\"abc\""]. *)
  | Compound_literal
      (** a variable with no name, as `(int[]){ 1, 2 }`. Outside of a function
          it lasts as long as the program. *)
  | Size  (** `sizeof(x)`, `sizeof x` or `alignof(T)` *)
  | Other

val declarations : unit_ -> cursor list
(** [declarations unit_] is what is at the top level: first the definitions of
    macros, and then the declarations in order. Those of every file that was
    included are there, and the macros that clang defines itself. *)

val children : cursor -> cursor list
(** [children cursor] is the nodes right below [cursor], in order: the fields of
    a struct, the enumerators of an enum, the initializer of a variable. *)

val kind : cursor -> kind

val name : cursor -> string
(** [name cursor] is what [cursor] is called. It is empty for a field with no
    name, as in `int : 3;`. For a struct with no tag clang makes up a text,
    unless a typedef names it, so ask {!is_anonymous} first. *)

val place : cursor -> place

val type_ : cursor -> ty
(** [type_ cursor] is the type of the variable, function, field or expression at
    [cursor], or the type that a struct, union or enum there declares. *)

val tokens : unit_ -> cursor -> string list
(** [tokens unit_ cursor] is the words that [cursor] is written as. Those of a
    macro start with its name: `#define LIMIT 10` gives [["LIMIT"; "10"]]. *)

val source : cursor -> string
(** [source cursor] is a declaration as C, with its body and with every macro
    replaced. After `#define SIZE 7`, that of `static int area = SIZE;` is
    `static int area = 7`. An enumerator that is used is only its name, whatever
    its value. *)

val definition : cursor -> cursor option
(** [definition cursor] is the declaration that says what [cursor] is, wherever
    it is in the unit: that of a struct or an enum with the members, or that of
    a function with the body. It is [None] if the unit has none, as for `struct
    file;` alone. *)

val parent : cursor -> cursor
(** [parent cursor] is what [cursor] is written in: a struct, or the whole file.
*)

val equal : cursor -> cursor -> bool

val referenced : cursor -> cursor
(** [referenced cursor] is the declaration that a [Reference] or a
    [Type_reference] names. *)

val is_function_like : cursor -> bool
(** [is_function_like cursor] is whether a [Macro] has parameters, as `SQUARE`
    has in `#define SQUARE(x) ((x) * (x))`. *)

(** {2 Structs with no name}

    C has three ways to leave out the tag of a struct. Only the first makes its
    members those of the struct around it:

    {v
                                       is_anonymous   is_anonymous_member
    struct { int a; };                 true           true
    struct { int b; } named;           true           false
    typedef struct { int w; } Size;    false          false
    v}

    The first two are inside another struct. *)

val is_anonymous : cursor -> bool
(** [is_anonymous cursor] is whether a struct, union or enum has no tag and no
    typedef that names it. *)

val is_anonymous_member : cursor -> bool
(** [is_anonymous_member cursor] is whether [cursor] is a struct or a union that
    is itself a member with no name of the one around it. *)

(** {2 What is asked of one kind of cursor} *)

val bit_width : cursor -> int option
(** [bit_width field] is the number of bits of a bit-field, as 3 for `int bits :
    3;`, and [None] for any other field. *)

(** Which files share a function or a variable. *)
type linkage =
  | External  (** there is one symbol to link against, in some other file *)
  | Internal
      (** each C file has its own: it is `static`, or an `inline` function with
          no `extern` *)

val linkage : cursor -> linkage
(** [linkage cursor] is that of a function or a variable. *)

val is_thread_local : cursor -> bool
(** [is_thread_local variable] is whether each thread has its own, as with
    `_Thread_local int n;`. *)

val field_bit_offset : cursor -> int
(** [field_bit_offset field] is where [field] starts in its struct, in bits. *)

val underlying : cursor -> ty
(** [underlying typedef] is the type that a typedef stands for. *)

val enumerator_value : enum:cursor -> cursor -> Z.t
(** [enumerator_value ~enum enumerator] is the value of [enumerator], which is
    in [enum]. The type of the enum says whether the value is read as signed. *)

val enum_type : cursor -> ty
(** [enum_type enum] is the integer type that clang stores [enum] as. *)

val integer_value : cursor -> Z.t option
(** [integer_value variable] is the value of the initializer of [variable]. It
    is [None] when clang cannot work it out, or when it is no integer.

    A value does not show that the initializer is a constant. For `int n =
    (tick(), 3);` this is 3, as clang needs only what is after the comma, though
    `tick()` is a call. *)

val floating_value : cursor -> Floating.value option
(** [floating_value variable] is the value of the initializer of [variable],
    when clang can work it out and it has a floating type. *)

(** {1 Types} *)

(** What a type is once typedefs are looked through: with `typedef int Id;`, the
    shape of `Id` is an [Integer]. *)
type shape =
  | Void
  | Bool
  | Integer of Integer.t
  | Floating of Floating.t
  | Pointer of ty
  | Record of cursor  (** a struct or a union *)
  | Enumeration of cursor
  | Function_type  (** {!signature} has its parts *)
  | Array of { element : ty; length : int }
  | Unsized_array of ty
      (** an array of these elements with no length, or one that is not constant
      *)
  | Invalid  (** the type of a declaration with an error *)
  | Unknown_shape
      (** a type that is none of these, such as `_Complex double` *)

val shape : ty -> shape

val text : ty -> string
(** [text ty] is the type as C writes it, with the names of its typedefs. *)

(** {2 Qualifiers}

    These are about the type itself and not about what it points to: `int*
    const` is const, and `const int*` is not. *)

val is_const : ty -> bool
val is_volatile : ty -> bool
val is_restrict : ty -> bool

val is_non_null : ty -> bool
(** [is_non_null ty] is whether a pointer is marked as never null, by `_Nonnull`
    or a pragma of clang. *)

val size : ty -> int
(** [size ty] is the size in bytes of a type that has one. *)

val member_bit_offset : ty -> string -> int
(** [member_bit_offset ty name] is where the member [name] of a struct or a
    union starts, in bits. The member can also be in an anonymous one inside
    [ty], and is then still counted from the start of [ty]. The result is
    negative if there is no such member. *)

val alignment : ty -> int
(** [alignment ty] is the alignment in bytes. What a typedef on the way adds to
    it is left out. *)

type signature = { result : ty; params : ty list; is_variadic : bool }

val signature : ty -> signature
(** [signature ty] is the parts of a function's type. A parameter has the type
    that it is written with, so `int numbers[]` is an array here and not the
    pointer that C makes of it. *)
