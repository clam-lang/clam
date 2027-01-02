(** The errors and warnings of the checker, one function for each.

    A function makes a message and does not report it: the caller gives the
    result to [State.report], or the function itself to [State.reject]. So the
    same mistake reads the same wherever it is found. The words are those of
    rustc where it has the same error.

    This is all that [mismatch] says for one line of a program:

    {v
    error: mismatched types
        +- main.clm:2:12
      2 |      return p;
        |             ^ expected `int*`, found `int*?`
        = help: check it first, as in `if (p)`, or use `p!` if it is never null
    v}

    The first line is the message. The words beside the [^] are the label, and
    they are at the [span] that each function takes.

    {1:examples The examples}

    Below, each function has a line of Clam and the message that it gets. A note
    or a label is quoted only where it adds something. A line is in the body of
    [example] here, unless it declares something itself:

    {v
    void nothing() {}
    int one() { return 1; }
    type Point = struct { int x; int y; };
    type Number = union { int whole; float real; };
    type Link = union { int* to; };
    type Flags = struct { int mode : 3; };
    type Lists = struct { int[] first; };
    type Pair = struct { int[2] both; };
    type Color = enum { Red, Green };
    type Shape = enum union { float circle; float square; void none; };
    Pair pair() { return { { 1, 2 } }; }
    Shape shape() { return { .none = {} }; }
    type Word = int;
    type Place = Point;

    void example(int n, double d, int* p, int* q, int*? maybe, int*?* inner,
                 int[] xs, void* raw, void()* done, void()*? callback,
                 const int fixed, Point point, Flags flags, Color color) {
        // the line
    }
    v} *)

module Diagnostic = Source.Diagnostic

(** {1 Types that do not agree} *)

(** Who declares what a value of some type is required for. *)
type asked_by =
  | Clam
  | C_header  (** the value is an argument for a function of a C header *)

val mismatch :
  Source.Span.t ->
  asked_by:asked_by ->
  expected:Ty.t ->
  found:Ty.slot ->
  lost_alignment:Lost_alignment.t option ->
  is_null_constant:bool ->
  Diagnostic.t
(** [mismatch span ~asked_by ~expected ~found ~lost_alignment ~is_null_constant]
    is for a value of another type than the one required:

    {v
    int* r = maybe;

    error: mismatched types
    v}

    The label is ``expected `int*`, found `int*?` ``. A name that is of two
    types here is shown with its module, as [Ty.distinguishing_texts] does.
    Notes say what the reader can do, such as to check a pointer that may be
    null, or which qualifier a conversion would remove. [lost_alignment] is for
    a pointer to something that may be less aligned than the one required says.

    For a pointer that may be null where [asked_by] is a [C_header], a note says
    that the header marks the parameter, as its declaration is not in the
    program:

    {v
    s::strlen(text);       where `text` is a `char*?`

    note: the C header says that this argument must not be null
    v}

    [is_null_constant] is what {!Constant.is_null_constant} says of the value,
    and only then is there a help to write `nullptr`: for `maybe = 0;`, and not
    for `maybe = n;`. *)

val operands_differ :
  Source.Span.t ->
  operator:string ->
  lhs:Ty.slot ->
  rhs:Ty.slot ->
  has_null_constant:bool ->
  Diagnostic.t
(** [operands_differ span ~operator ~lhs ~rhs ~has_null_constant] is for two
    operands that no conversion gives one type:

    {v
    color == 1;

    error: cannot apply `==` to `Color` and `int`
    v}

    It is also for the two branches of a `?:`, with ["?:"] as the operator.
    [has_null_constant] is whether one of the two is a null pointer constant in
    C, as in `maybe == 0`, which gets a help to write `nullptr`. *)

val no_arithmetic : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_arithmetic span ty] is for an operand that is not a number:

    {v
    color + 1;

    error: cannot do arithmetic on `Color`
    v} *)

val not_comparable : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t
(** [not_comparable span ~operator ty] is for a comparison of two values of one
    type that has none:

    {v
    point == point;

    error: cannot apply `==` to `Point`
    v} *)

val functions_in_order : Source.Span.t -> operator:string -> Diagnostic.t
(** [functions_in_order span ~operator] is for `<`, `>`, `<=` or `>=` between
    pointers to functions:

    {v
    one < one;

    error: cannot compare pointers to functions with `<`
    v} *)

val not_a_condition : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_a_condition span ty] is for a condition that is neither true nor false:

    {v
    if (point) { return; }

    error: mismatched types
    v}

    The label is ``expected a number, a `bool`, or a pointer, found `Point` ``.
*)

val not_switchable : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_switchable span ty] is for a `switch` on a value that has no cases:

    {v
    switch (d) { default: break; }

    error: cannot `switch` on a value of type `double`
    v} *)

(** {1 A type where a value must be} *)

val type_as_value : Source.Span.t -> Diagnostic.t
(** [type_as_value span] is for the name of a type where a value must be:

    {v
    auto t = Point;

    error: expected a value, found a type
    v} *)

val type_in_parens : Source.Span.t -> Diagnostic.t
(** [type_in_parens span] is for a type in parentheses where a value must be. C
    reads this as a cast of `-n`, and Clam as a subtraction:

    {v
    (Word)-n;

    error: expected a value, found a type
    v}

    The help says how to write the cast: `(T)(-x)`. *)

val function_type_as_value : Source.Span.t -> Diagnostic.t
(** [function_type_as_value span] is for a function type where a value must be,
    which is read as a product. With a type `Word`:

    {v
    (Word*(Word))p;

    error: cannot use a function type by value
    v}

    The help has the type of a pointer to the function. *)

val cast_before_postfix : Source.Span.t -> Diagnostic.t
(** [cast_before_postfix span] is for a cast that a member, an index or a call
    follows. In C it is a cast of `(point).x`, and as Clam reads it, of `point`:

    {v
    (Place)(point).x;

    error: ambiguous cast
    v}

    [span] is that of the cast alone. *)

val cast_operands : Source.Span.t -> Diagnostic.t
(** [cast_operands span] is for a cast of no value or of several:

    {v
    (Word)(n, n);

    error: invalid operand of a cast
    v} *)

(** {1 Pointers} *)

val not_a_pointer : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_a_pointer span ty] is for `*` on what is not a pointer:

    {v
    *n;

    error: type `int` cannot be dereferenced
    v} *)

val no_elements_of_void : Source.Span.t -> Diagnostic.t
(** [no_elements_of_void span] is for indexing or slicing a `void*`, as `void`
    has no size:

    {v
    raw[0];

    error: cannot index or slice a `void*`
    v} *)

val optional_pointer : Source.Span.t -> Ty.t -> Diagnostic.t
(** [optional_pointer span ty] is for reading through a pointer that may be
    null, also for a member or an element of what it points to:

    {v
    *maybe;

    error: cannot dereference a pointer that may be null
    v} *)

val not_optional : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t
(** [not_optional span ~operator ty] is for a `??` or a `!` on what is no
    pointer:

    {v
    n ?? 1;

    error: cannot apply `??` to `int`
    v}

    A pointer that is never null gets a warning instead: [unused_default] or
    [unused_assertion]. *)

val unused_default : Source.Span.t -> Diagnostic.t
(** [unused_default span] is for the left side of a `??` that is never null:

    {v
    p ?? q;

    warning: unnecessary `??`
    v} *)

val unused_assertion : Source.Span.t -> Diagnostic.t
(** [unused_assertion span] is for the `p` of a `p!` that is never null:

    {v
    p!;

    warning: unnecessary `!`
    v} *)

val known_comparison : Source.Span.t -> holds:bool -> Diagnostic.t
(** [known_comparison span ~holds] is for a pointer that is never null and is
    compared to `nullptr`. [holds] is what the comparison gives:

    {v
    p != nullptr;

    warning: comparison is always true
    v} *)

val like_a_power : in_hexadecimal:string -> Source.Span.t -> Diagnostic.t
(** [like_a_power ~in_hexadecimal span] is for an exclusive or of two decimal
    numbers that someone can mean as a power:

    {v
    int mask = 2 ^ 31;

    warning: exclusive or looks like a power
      = help: if it is meant, write a number in hexadecimal: `0x2`
    v}

    [in_hexadecimal] is the first number, ["0x2"]. *)

(** {1 Variables with no value} *)

val unset : Source.Span.t -> string -> Ty.t -> Diagnostic.t
(** [unset span name ty] is for the use of the variable [name] where some path
    has given it no value:

    {v
    int x;
    x + 1;

    error: used variable `x` is possibly uninitialized
    v}

    For a struct, a union or an array, a help says that it must be assigned to
    as a whole. An assignment to one member does not count. *)

val no_initializer : Source.Span.t -> Diagnostic.t
(** [no_initializer span] is for a variable of a module that has no value:

    {v
    int count;

    error: module-level variable without an initializer
    v} *)

(** {1 Places, members and elements} *)

val no_address : Source.Span.t -> Diagnostic.t
(** [no_address span] is for `&` on what is in no place:

    {v
    &(n + 1);

    error: cannot take the address of this expression
    v} *)

val no_members : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_members span ty] is for `.` on a type that has no members:

    {v
    n.x;

    error: type `int` has no members
    v} *)

val no_member : Source.Span.t -> name:string -> Ty.t -> Diagnostic.t
(** [no_member span ~name ty] is for a member that a struct or a union does not
    have:

    {v
    point.z;

    error: no member `z` on type `Point`
    v} *)

val not_indexable : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_indexable span ty] is for an index on what has no elements:

    {v
    n[0];

    error: cannot index into a value of type `int`
    v} *)

val not_sliceable : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_sliceable span ty] is for a slice of what is neither an array nor a
    slice:

    {v
    p[0..1];

    error: cannot slice a value of type `int*`
    v}

    A pointer can be indexed, but its length is not known, so it cannot be
    sliced. *)

val no_elements_of_function : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_elements_of_function span ty] is for indexing or slicing a pointer to a
    function:

    {v
    done[0];

    error: cannot index or slice a pointer to a function
    v} *)

val not_an_integer : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_an_integer span ty] is for another type where an integer is needed,
    such as an index:

    {v
    xs[d];

    error: mismatched types
    v}

    The label is ``expected an integer, found `double` ``. *)

val slice_of_value : Source.Span.t -> Diagnostic.t
(** [slice_of_value span] is for an array that would convert to a slice but is
    in no place, so that there is nothing for the slice to point to:

    {v
    int[] ys = pair().both;

    error: a slice of an array that is in no variable is not supported
    v} *)

val part_of_slice : Source.Span.t -> Diagnostic.t
(** [part_of_slice span] is for an assignment to the `len` or the `ptr` of a
    slice, or a pointer to one:

    {v
    xs.len = 1;

    error: changing or pointing to the `ptr` or the `len` of a slice is not supported
    v} *)

val no_slice_member : Source.Span.t -> string -> Diagnostic.t
(** [no_slice_member span name] is for a member of a slice other than `ptr` and
    `len`:

    {v
    xs.size;

    error: no member `size` on a slice
    v} *)

(** {1 Braced initializers} *)

val too_many_elements : Source.Span.t -> Ty.t -> Diagnostic.t
(** [too_many_elements span ty] is for a value with no element left for it:

    {v
    int[2] ys = { 1, 2, 3 };

    error: too many values for `int[2]`
    v} *)

val too_few_elements :
  Source.Span.t ->
  Ty.t ->
  given:int ->
  length:int ->
  has_zero:bool ->
  Diagnostic.t
(** [too_few_elements span ty ~given ~length ~has_zero] is for an array of
    [length] elements with [given] values, none of which has a designator:

    {v
    int[3] ys = { 1 };

    error: missing elements in initializer of `int[3]`
    v}

    The label is `expected 3 values, found 1`. If an element [has_zero], a help
    offers empty braces, which make every element zero. *)

val no_designated_member : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_designated_member span ty] is for a designator such as `.x` for what is
    no struct or union:

    {v
    int[1] ys = { .x = 1 };

    error: designator of a member in initializer of `int[1]`
    v} *)

val no_designated_element : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_designated_element span ty] is for a designator such as `[0]` for what
    is no array:

    {v
    Point r = { [0] = 1 };

    error: designator of an element in initializer of `Point`
    v} *)

val designator_inside : Source.Span.t -> Ty.t -> Diagnostic.t
(** [designator_inside span ty] is for a designator that goes into an enum union
    or a slice:

    {v
    Lists lists = { .first[0] = 1 };

    error: a designator for a part of a `int[]` is not supported
    v} *)

val index_out_of_bounds : Source.Span.t -> Ty.t -> Diagnostic.t
(** [index_out_of_bounds span ty] is for a designator of an element that the
    array does not have:

    {v
    int[2] ys = { [2] = 1 };

    error: index out of bounds of `int[2]`
    v}

    For an index in an expression, see [always_fails]. *)

val braced_scalar : Source.Span.t -> Ty.t -> Diagnostic.t
(** [braced_scalar span ty] is for braces where a number or a pointer is
    required:

    {v
    int x = { 1 };

    error: a braced initializer for `int` is not implemented yet
    v} *)

val braced_abstract : Source.Span.t -> Ty.t -> Diagnostic.t
(** [braced_abstract span ty] is for braces where a type of a functor's
    parameter is required:

    {v
    module type Ord { type Key; }
    module first(elem : Ord) {
        elem::Key none() { return {}; }
    }

    error: cannot initialize a `Key` with braces
    v} *)

val braced_unknown : Source.Span.t -> Diagnostic.t
(** [braced_unknown span] is for braces where nothing says which type they are
    of:

    {v
    auto x = { 1 };

    error: type annotation needed
    v} *)

val too_many_members : Source.Span.t -> Ty.t -> Diagnostic.t
(** [too_many_members span ty] is for a value with no member left for it:

    {v
    Point r = { 1, 2, 3 };

    error: too many values for `Point`
    v} *)

(** A step into a value: `.x` or `[2]`. *)
type step = Member of string | Element of int

(** What a braced initializer leaves out. A path is that from the whole value to
    the part: `ends[1].x` is [[Member "ends"; Element 1; Member "x"]]. *)
type missing =
  | Part of step list  (** one member: `ends[1].x` *)
  | Elements of { within : step list; first : int; last : int }
      (** the elements from [first] to [last] of the array that [within] leads
          to: `[1]` to `[3]` *)
  | One_of of missing list
      (** any one of these would do, as they are the members of an anonymous
          union: "one of (`whole`, `real`)" *)

val missing_elements :
  Source.Span.t -> Ty.t -> missing list -> has_zero:bool -> Diagnostic.t
(** [missing_elements span ty missing ~has_zero] is for an array with
    designators, or a slice, that leaves out the elements [missing]:

    {v
    int[5] ys = { [0] = 1, [4] = 1 };

    error: missing elements in initializer of `int[5]`
    v}

    The label is ``missing `[1]` to `[3]` ``. It lists at most five, and then
    says `and others`. [has_zero] is as for [too_few_elements]. *)

val missing_members :
  Source.Span.t ->
  Ty.t ->
  is_empty:bool ->
  without_zero:Ty.member option ->
  missing list ->
  Diagnostic.t
(** [missing_members span ty ~is_empty ~without_zero missing] is for a struct or
    a union that leaves out the parts [missing]:

    {v
    Point r = { .x = 1 };

    error: missing member in initializer of `Point`
    v}

    The label is ``missing `y` ``. [is_empty] is whether the braces have nothing
    in them, and [without_zero] is a member that empty braces cannot make zero,
    such as a `T*`. If there is one, empty braces are not offered as the way
    out, and if they are what was written, a note names that member. *)

val no_member_given :
  Source.Span.t -> without_zero:Ty.member option -> Ty.t -> Diagnostic.t
(** [no_member_given span ~without_zero ty] is for empty braces for a union that
    has no zero:

    {v
    Link link = {};

    error: missing member in initializer of union `Link`
    v}

    [without_zero] is the member whose type has none. A note names it. *)

val several_members : Source.Span.t -> Ty.t -> Diagnostic.t
(** [several_members span ty] is for a second member of a union:

    {v
    Number r = { .whole = 1, .real = 2 };

    error: multiple members in initializer of union `Number`
    v} *)

(** {1 Numbers and literals} *)

val not_for_floating : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t
(** [not_for_floating span ~operator ty] is for an operator that only integers
    have:

    {v
    d % 2;

    error: cannot apply `%` to `double`
    v} *)

val constant_does_not_fit :
  Source.Span.t -> becomes:Typed.constant -> Ty.t -> Diagnostic.t
(** [constant_does_not_fit span ~becomes ty] is for a constant that would
    convert to another number. [becomes] is that number:

    {v
    unsigned char c = 300;

    error: constant does not fit in `unsigned char`
    v}

    The label is ``would become `44` ``, and the help is the cast that does it.
*)

val constexpr_does_not_fit :
  Source.Span.t -> becomes:Typed.constant -> Ty.t -> Diagnostic.t
(** [constexpr_does_not_fit span ~becomes ty] is for the value of a `constexpr`
    constant that would convert to another integer, to another `bool`, or to an
    infinity. [becomes] is what it would be:

    {v
    constexpr unsigned all = -1;

    error: constant does not fit in `unsigned int`
    v}

    The label is ``would become `4294967295` ``, and `too large` for a floating
    type. A note says that a constant has the value that is written, and the
    help is the cast. *)

val constexpr_rounded :
  Source.Span.t ->
  becomes:Typed.constant ->
  literal:string option ->
  Ty.t ->
  Diagnostic.t
(** [constexpr_rounded span ~becomes ~literal ty] is for the value of a
    `constexpr` constant that the floating type [ty] does not have, and that it
    rounds to [becomes]:

    {v
    constexpr float tenth = 0.1;

    error: constant cannot be represented exactly in `float`
    v}

    The label is `would be rounded`, or `would become zero` for `1e-60`. The
    help is to write [literal], which is `0.1f` here. If it is [None], the help
    is the cast: for a value that is not written as one floating literal, as
    `1.0 / 3`, and for `1e-60`, as `1e-60f` is zero too. *)

(** What to write instead of a floating value, where an integer is needed. *)
type integer_help =
  | Write_integer of string
      (** the literal to write: `2` for `2.0`, and `10000000000000000000u` for
          `1e19`, which has no type without the `u` *)
  | Write_cast  (** `(int)(...)`, for `2.5` and for what is not a literal *)
  | No_integer
      (** nothing, as the type does not have the value: `1e30` as an `int` *)

val constexpr_from_floating :
  Source.Span.t ->
  help:integer_help ->
  expected:Ty.t ->
  found:Ty.t ->
  Diagnostic.t
(** [constexpr_from_floating span ~help ~expected ~found] is for a `constexpr`
    constant of the type [expected], which is an integer type or `bool`, whose
    value is of the floating type [found]:

    {v
    constexpr int two = 2.0;

    error: mismatched types
    v}

    The label is ``expected `int`, found `double` ``. The [help] here is
    [Write_integer "2"]. *)

val constant_has_no_value : Source.Span.t -> Ty.t -> Diagnostic.t
(** [constant_has_no_value span ty] is for a constant that not even a cast could
    convert to [ty]:

    {v
    int x = 1e30;

    error: constant does not fit in `int`
    v}

    The label is ``cannot be converted to `int` ``, and no cast is offered. *)

val literal_too_large : Source.Span.t -> Ty.t -> Diagnostic.t
(** [literal_too_large span ty] is for a floating literal that is larger than
    any number of its type:

    {v
    1e999;

    error: literal out of range for `double`
    v} *)

val not_for_c : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_for_c span ty] is for an argument for the `...` of a C function that C
    could not take:

    {v
    module stdio = #include "<stdio.h>";

    stdio::printf(c"%d", xs);

    error: cannot pass `int[]` to a variadic function
    v} *)

val integer_too_large : Source.Span.t -> Diagnostic.t
(** [integer_too_large span] is for an integer literal that no integer type has:

    {v
    99999999999999999999;

    error: integer literal is too large
    v} *)

(** {1 Casts and conversions} *)

val conversion_arguments : Source.Span.t -> string -> Diagnostic.t
(** [conversion_arguments span macro] is for a conversion such as `#to_enum`
    with other arguments than a type and a value. [macro] is its name:

    {v
    #to_enum(Color);

    error: invalid arguments to `#to_enum`
    v} *)

val no_conversion : Source.Span.t -> from:Ty.slot -> into:Ty.t -> Diagnostic.t
(** [no_conversion span ~from ~into] is for a cast between types that have none:

    {v
    (int)(point);

    error: casting `Point` to `int` is invalid
    v} *)

val casts_away_inner_null :
  Source.Span.t -> from:Ty.t -> into:Ty.t -> Diagnostic.t
(** [casts_away_inner_null span ~from ~into] is for a cast that hides that a
    pointer behind the pointer may be null:

    {v
    (int** )(inner);

    error: casting `int*?*` to `int**` skips a null check
    v} *)

val casts_away_null : Source.Span.t -> from:Ty.t -> into:Ty.t -> Diagnostic.t
(** [casts_away_null span ~from ~into] is for a cast of what may be null to a
    pointer that may not:

    {v
    (int* )(maybe);

    error: casting `int*?` to `int*` skips a null check
    v} *)

val cast_drops_restrict :
  Source.Span.t -> from:Ty.t -> into:Ty.t -> position:int -> Diagnostic.t
(** [cast_drops_restrict span ~from ~into ~position] is the warning for a cast
    between pointers to functions that drops the `restrict` of the parameter at
    [position], counted from 1. The cast is legal, as in C, but a call through
    the result can then pass pointers that overlap:

    {v
    int sum(int* restrict a, int* restrict b, int n) { return *a + *b + n; }
    auto loose = (int(int* p, int* q, int n)* )sum;

    warning: casting `int(int* restrict, int* restrict, int)*` to `int(int*, int*, int)*` drops `restrict` from parameter 1
    v} *)

val not_a_value : Source.Span.t -> Diagnostic.t
(** [not_a_value span] is for the use of what a `void` function returns:

    {v
    auto x = nothing();

    error: cannot use a value of type `void`
    v} *)

(** {1 Calls} *)

val not_a_function : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_a_function span ty] is for a call of what is no function:

    {v
    n(1);

    error: expected a function, found `int`
    v} *)

val optional_function : Source.Span.t -> Ty.t -> Diagnostic.t
(** [optional_function span ty] is for a call through a pointer that may be
    null:

    {v
    callback();

    error: cannot call a pointer that may be null
    v} *)

val argument_count :
  Source.Span.t -> signature:Ty.signature -> found:int -> Diagnostic.t
(** [argument_count span ~signature ~found] is for a call with [found]
    arguments, which is not what the [signature] has:

    {v
    one(1);

    error: this function takes 0 arguments but 1 argument was supplied
    v} *)

(** {1 Assignments} *)

val not_a_variable : Source.Span.t -> Diagnostic.t
(** [not_a_variable span] is for an assignment to what is in no place:

    {v
    n + 1 = 2;

    error: cannot assign to this expression
    v} *)

val assigned_const : Source.Span.t -> Ty.slot -> Diagnostic.t
(** [assigned_const span slot] is for an assignment to a place that is `const`,
    or has something in it that is:

    {v
    fixed = 2;

    error: cannot assign to a `const` value
    v}

    [slot] is what the place holds, and is one that [Value_facts.is_assignable]
    rejects. The label is ``has type `const int` ``, or `` `P` has a `const`
    member ``. *)

(** {1 `return` and `auto`} *)

val return_without_value : Source.Span.t -> Ty.t -> Diagnostic.t
(** [return_without_value span ty] is for a `return;` in a function that returns
    a [ty]:

    {v
    int example() {
        return;
    }

    error: `return;` in a function that returns `int`
    v} *)

val return_with_value : Source.Span.t -> Diagnostic.t
(** [return_with_value span] is for a value that a `void` function returns:

    {v
    return 1;

    error: `return` with a value in a function that returns `void`
    v} *)

val inferred_without_initializer : Source.Span.t -> Diagnostic.t
(** [inferred_without_initializer span] is for an `auto` with nothing to take
    its type from:

    {v
    auto x;

    error: `auto` variable without an initializer
    v} *)

val inferred_several : Source.Span.t -> Diagnostic.t
(** [inferred_several span] is for an `auto` with a second variable, which is
    what [span] is of:

    {v
    auto x = 1, y = 2;

    error: `auto` cannot declare more than one variable
    v} *)

(** {1 Jumps and `defer`} *)

val nothing_to_leave : Source.Span.t -> Diagnostic.t
(** [nothing_to_leave span] is for a `break` with nothing around it to leave:

    {v
    break;

    error: `break` outside of a loop or a `switch`
    v} *)

val nothing_to_continue : Source.Span.t -> Diagnostic.t
(** [nothing_to_continue span] is for a `continue` with no loop around it:

    {v
    continue;

    error: `continue` outside of a loop
    v} *)

val no_such_label : Source.Span.t -> string -> Diagnostic.t
(** [no_such_label span name] is for a `break` or a `continue` that names a
    label that nothing around it has:

    {v
    loop { break outer; }

    error: cannot find an enclosing label `outer`
    v} *)

val continue_of_switch : Source.Span.t -> string -> Diagnostic.t
(** [continue_of_switch span name] is for a `continue` that names the label of a
    `switch`, which has no next iteration:

    {v
    pick: switch (n) { default: continue pick; }

    error: `continue` to a labeled `switch`
    v} *)

val leaves_deferred : string -> Source.Span.t -> Diagnostic.t
(** [leaves_deferred jump span] is for a jump out of a deferred statement.
    [jump] is its keyword:

    {v
    defer return;

    error: `return` out of a deferred statement
    v} *)

(** What a `defer` is the only statement in: an `if` that has no `else`, or an
    `else`, a loop, or an `if` that has one. *)
type body = If_without_else | Other_body

val defer_alone : body -> Source.Span.t -> Diagnostic.t
(** [defer_alone body span] is for a `defer` that is all there is in the [body]
    of another statement, so that it runs at once:

    {v
    if (n > 0) defer nothing();

    warning: `defer` is the only statement in its block
    v}

    For an [If_without_else], a help says to write the `if` inside the `defer`.
*)

val label_twice :
  Source.Span.t -> string -> earlier:Source.Span.t -> Diagnostic.t
(** [label_twice span name ~earlier] is for a label that the function has
    already. [earlier] is where:

    {v
    a: loop { break; }
    a: loop { break; }

    error: the label `a` is declared multiple times
    v} *)

(** {1 Cases of a `switch`} *)

val falls_through : Source.Span.t -> Diagnostic.t
(** [falls_through span] is for a case that is reached from the end of the one
    before it, without a `[[fallthrough]];`:

    {v
    switch (n) { case 0: nothing(); default: break; }

    warning: implicit fallthrough into a `switch` case
    v} *)

val case_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
(** [case_twice span ~earlier] is for a second case for the same value:

    {v
    switch (n) { case 1: case 1: break; }

    error: duplicate `case` value
    v} *)

val default_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
(** [default_twice span ~earlier] is for a second `default`:

    {v
    switch (n) { default: default: break; }

    error: multiple `default` labels in one `switch`
    v} *)

(** {1 Constants, and operations that always fail} *)

val width_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [width_not_constant span error] is for the width of a bit-field that has no
    value:

    {v
    type Bits = struct { int low : 1 / 0; };

    error: evaluation of the width of a bit-field failed
    v} *)

val index_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [index_not_constant span error] is for a designator whose index has no
    value:

    {v
    int[2] ys = { [n] = 1 };

    error: attempt to use a non-constant value in the index of a designator
    v} *)

val always_fails : Source.Span.t -> Constant.undefined -> Diagnostic.t
(** [always_fails span undefined] is for an operation that would stop the
    program each time it runs. The label says why:

    {v
    n / 0;

    error: this operation will fail at run time
    v}

    See {!Failures} for how these are found. *)

val qualified_constexpr :
  Source.Span.t -> [ `Volatile | `Restrict ] -> Diagnostic.t
(** [qualified_constexpr span qualifier] is for the name at [span] of a
    `constexpr` constant whose type has a [qualifier] that C23 does not allow
    there (6.7.2), also through a typedef:

    {v
    constexpr volatile int N = 1;

    error: a `constexpr` constant cannot be `volatile`
    v}

    The label is ``this is `volatile` ``. *)

val address_of_constexpr : Source.Span.t -> Diagnostic.t
(** [address_of_constexpr span] is for `&` on a `constexpr` constant. C23 gives
    it an address, as it is an object, but Clam has only its value:

    {v
    constexpr int LIMIT = 64;

    &LIMIT;

    error: taking the address of a `constexpr` constant is not implemented yet
    v}

    `&` on an enumerator or a macro of a C header gets {!no_address}. *)

val address_of_bits : Source.Span.t -> Diagnostic.t
(** [address_of_bits span] is for a pointer to a bit-field:

    {v
    &flags.mode;

    error: cannot take the address of a bit-field
    v} *)

val address_of_unaligned : Source.Span.t -> Diagnostic.t
(** [address_of_unaligned span] is for a pointer to a member of a packed C
    struct, which may be where the member's type cannot be. The declaration is
    that of a C header, `own.h`:

    {v
    // own.h
    struct __attribute__((packed)) header { char kind; int length; };

    // main.clm
    module own = #include "own.h";

    void example(struct own::header* h) {
        &h.length;
    }

    error: cannot take the address of a value that may be unaligned
    v}

    A slice of an array in such a struct gets the same error. *)

val constant_not_constant :
  Source.Span.t -> Constant.error -> Diagnostic.t option
(** [constant_not_constant span error] is for the initializer of a `constexpr`
    constant that has no value:

    {v
    int start = 1;
    constexpr int LIMIT = start;

    error: attempt to use a non-constant value in a constant
    v} *)

val length_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [length_not_constant span error] is for the length of an array that has no
    value:

    {v
    int[1 / 0] ys = {};

    error: evaluation of the length of an array failed
    v} *)

val case_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [case_not_constant span error] is for a `case` whose value is not known:

    {v
    switch (n) { case n: break; }

    error: attempt to use a non-constant value in a `case` label
    v} *)

val enumerator_not_constant :
  Source.Span.t -> Constant.error -> Diagnostic.t option
(** [enumerator_not_constant span error] is for an enumerator whose value is not
    known:

    {v
    type Bad = enum { None = 1 / 0 };

    error: evaluation of an enumerator failed
    v} *)

(** {2 Calls of `constexpr` functions}

    Where a constant is needed, a call of a `constexpr` function runs at compile
    time. Each [*_not_constant] function above reports what stops it, with the
    same words for what the constant is for:

    {v
    constexpr int next(int n) { return n + 1; }
    int big = next(2147483647);

    error: evaluation of the initializer of a module-level variable failed
      label at `n + 1`: this overflows
      label at `next(2147483647)`: in this call
    v}

    A loop that never ends takes more steps than the limit, which the label
    gives, with the help ``raise the limit with `-fconstexpr-steps=N` ``. A
    recursion that never ends nests more calls than the limit, which the label
    gives, with the help ``raise the limit with `-fconstexpr-depth=N` ``. A
    result that points to a local of the call is ``a constant cannot point to
    memory of its evaluation``. A function that is not `constexpr` cannot run at
    all:

    {v
    int one() { return 1; }
    int start = one();

    error: cannot call non-`constexpr` function `one` in a constant expression
    v}

    Two pointers to functions are never compared, also to one function, as two
    names may be one function. A pointer to a function is still not null:

    {v
    int get() { return 1; }
    constexpr bool same(int()* x, int()* y) { return x == y; }
    bool itself = same(get, get);

    error: cannot compare pointers to functions in a constant expression
      label at `x == y`: this compares pointers to functions
      label at `same(get, get)`: in this call
      note: two names may be one function, which is known only when the program is linked
    v}

    Not implemented yet are an argument that points to a variable of the module
    or is a slice that is not of a string literal, and a result that is a
    function of C. *)

val only_called :
  Source.Span.t -> name:string -> type_in_c:string -> Diagnostic.t
(** [only_called span ~name ~type_in_c] is for a function [name] of a C header
    that is used as a value, where its type [type_in_c] says that it is called
    in another way than a function of Clam.

    {v
    // own.h
    __attribute__((ms_abi)) int next(int n);

    int(int)* f = own::next;
    v}

    "`next` as a value, with the C type `int (int) __attribute__((ms_abi))`, is
    not implemented yet". *)

val non_constexpr_in_constexpr : Source.Span.t -> string -> Diagnostic.t
(** [non_constexpr_in_constexpr span name] is for a call of the function [name],
    which is not `constexpr`, in the body of a `constexpr` function. It is
    reported whether or not the function runs at compile time:

    {v
    int plain(int n) { return n; }
    constexpr int next(int n) { return plain(n) + 1; }

    error: cannot call non-`constexpr` function `plain` in a `constexpr` function
    v} *)

val given_by_module_type_not_known : Source.Span.t -> Diagnostic.t
(** [given_by_module_type_not_known span] is for a function of a module that has
    a module type, where what it is in that module is not known yet:

    {v
    module stdlib = #include "<stdlib.h>";
    module type Absolute { int abs(int n); }
    module own : Absolute = stdlib;

    constexpr int is_given(int(int)* f) { return 1; }
    constexpr int passes() { return is_given(own::abs); }
    int[passes()] cells = {};

    error: using a function of a module that has a module type as a value, in a
           call that a type or a `constexpr` constant needs, is not implemented
           yet
    v} *)

val variable_in_constexpr : Source.Span.t -> Diagnostic.t
(** [variable_in_constexpr span] is for a variable of a module in the body of a
    `constexpr` function, whose value changes while the program runs:

    {v
    int calls = 0;
    constexpr int next() { return calls + 1; }

    error: `constexpr` functions cannot refer to the variables of a module
    v} *)

(** {1 Enums and enum unions} *)

val missing_cases : Source.Span.t -> Ty.t -> string list -> Diagnostic.t
(** [missing_cases span ty names] is for a `switch` on an enum or an enum union
    with no `default` and no case for the [names]:

    {v
    switch (color) { case Red: break; }

    error: non-exhaustive `switch`: `Green` not covered
    v} *)

val case_not_named : Source.Span.t -> Ty.t -> Diagnostic.t
(** [case_not_named span ty] is for braces that do not say which case of an enum
    union they give:

    {v
    Shape s = { 1.0f };

    error: initializer of enum union `Shape` does not name a case
    v} *)

val several_cases : Source.Span.t -> Ty.t -> Diagnostic.t
(** [several_cases span ty] is for braces that give two cases, of which an enum
    union holds one:

    {v
    Shape s = { .circle = 1.0f, .none = {} };

    error: initializer of enum union `Shape` gives more than one case
    v} *)

val payload_of_void : Typed.member -> Source.Span.t -> Diagnostic.t
(** [payload_of_void case span] is for a value for a case that holds none. It is
    written with empty braces:

    {v
    Shape s = { .none = 1 };

    error: unexpected value for the `void` case `none`
    v} *)

val no_case : Source.Span.t -> string -> Ty.t -> Diagnostic.t
(** [no_case span name ty] is for a case that an enum union does not have, in an
    initializer or a label:

    {v
    Shape s = { .oval = 1.0f };

    error: no case `oval` on type `Shape`
    v} *)

val not_a_case_label : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_a_case_label span ty] is for a value as the label of a `switch` on an
    enum union:

    {v
    switch (shape()) { case 1: break; default: break; }

    error: expected a case of `Shape`
    v} *)

val case_of_other : Source.Span.t -> Ty.t -> Diagnostic.t
(** [case_of_other span ty] is for a case of an enum union in a `switch` on
    another type:

    {v
    switch (n) { case .circle: break; }

    error: case of an enum union in a `switch` on another type
    v} *)

val binds_nothing : Source.Span.t -> Typed.member -> Diagnostic.t
(** [binds_nothing span case] is for a variable for what a `void` case holds:

    {v
    switch (shape()) { case .none(x): break; default: break; }

    error: cannot bind the value of the `void` case `none`
    v} *)

val shared_binding : Source.Span.t -> Diagnostic.t
(** [shared_binding span] is for a variable in one of several labels, as it
    would have no value when another label is taken:

    {v
    switch (shape()) { case .circle(r): case .square: break; default: break; }

    error: cannot bind a value in a case with multiple labels
    v} *)

val pointer_into_value : Source.Span.t -> Diagnostic.t
(** [pointer_into_value span] is for a pointer to what a case holds, where the
    operand of the `switch` is in no place:

    {v
    switch (shape()) { case .circle( *r ): break; default: break; }

    error: cannot bind a pointer into a value that is in no variable
    v} *)

val falls_into_binding : Source.Span.t -> Diagnostic.t
(** [falls_into_binding span] is for falling through to a case that has a
    variable, which would have no value:

    {v
    switch (shape()) {
        case .none: nothing();
        case .circle(r): break;
        default: break;
    }

    error: cannot fall through to a case that binds a value
    v}

    A `[[fallthrough]];` does not help. *)

(** {1 `#to_enum`} *)

val not_to_enum : Source.Span.t -> Ty.t -> Diagnostic.t
(** [not_to_enum span ty] is for a `#to_enum` to a type that is no enum:

    {v
    #to_enum(int, n);

    error: `#to_enum` cannot convert to `int`
    v} *)

val not_from_integer : Source.Span.t -> from:Ty.t -> Diagnostic.t
(** [not_from_integer span ~from] is for a `#to_enum` of what is no integer:

    {v
    #to_enum(Color, d);

    error: `#to_enum` cannot convert from `double`
    v} *)

val no_such_enumerator : Source.Span.t -> Ty.t -> Diagnostic.t
(** [no_such_enumerator span ty] is for a `#to_enum` of a constant that no
    enumerator has:

    {v
    #to_enum(Color, 7);

    error: no enumerator of `Color` has this value
    v} *)

(** {1 The end of a function, and the variables of a module} *)

val end_without_return : Source.Span.t -> Ty.t -> Diagnostic.t
(** [end_without_return span ty] is for a body whose end can be reached in a
    function that returns a [ty]. [span] is that of its closing brace:

    {v
    int example() {
    }

    error: missing `return` in a function that returns `int`
    v} *)

val noreturn_can_return : Source.Span.t -> string -> Diagnostic.t
(** [noreturn_can_return span name] is for the body of the `noreturn` function
    [name] whose end can be reached. [span] is that of its closing brace:

    {v
    [[noreturn]] void example() {
    }

    error: `noreturn` function `example` can return
    v} *)

val return_in_noreturn : Source.Span.t -> string -> Diagnostic.t
(** [return_in_noreturn span name] is for a `return` at [span] in the `noreturn`
    function [name], also where control cannot get:

    {v
    [[noreturn]] void example() {
        return;
    }

    error: `return` in the `noreturn` function `example`
    v} *)

val unused_result_of_function :
  Source.Span.t -> string -> Attributes.mark -> Diagnostic.t
(** [unused_result_of_function span name mark] is for a call at [span] of the
    function [name], which is `nodiscard`, where nothing uses the result. The
    text of [mark] is a note:

    {v
    [[nodiscard("it can fail")]] extern int save();
    save();

    warning: unused return value of `save` that must be used
        = note: it can fail
    v} *)

val unused_result_of_type :
  Source.Span.t -> Ty.t -> Attributes.mark -> Diagnostic.t
(** [unused_result_of_type span ty mark] is for a call at [span] that returns a
    [ty], which is `nodiscard`, where nothing uses the result:

    {v
    [[nodiscard]] type Error = struct { int code; };
    extern Error* last();
    extern void each(Error()* f);

    f();

    warning: unused `Error` that must be used
    v} *)

val initializer_not_constant :
  Source.Span.t -> Constant.error -> Diagnostic.t option
(** [initializer_not_constant span error] is for a variable of a module whose
    initializer is not known:

    {v
    int first = 1;
    int start = first;

    error: attempt to use a non-constant value in the initializer of a module-level variable
    v} *)
