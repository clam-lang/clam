(** The values of constant expressions, which the compiler knows without running
    the program. The initializer of a module's variable must be one, and so must
    the label of a `case` and the length of an array.

    {1 An example}

    {v
    int[4] table = { 1, 2, 3, 4 };
    int* third = &table[1 + 1];
    v}

    [eval] goes from the leaves of the typed tree to its root, and each node
    takes the values of those under it:

    {v
    Address_of                        Address { table, [ To_element 2 ] }
      Element                         { table, [ To_element 2 ] }
        base: Variable table          { table, [] }
        index: Arith Add : int        Int_value 2, which is at most 3
                 Int 1                Int_value 1
                 Int 1                Int_value 1
    v}

    The address is not a number: only the linker knows that. It is the variable,
    and the path to the part of it that is pointed to.

    {1 What has no value}

    {v
    int* past = &table[4];       Undefined Out_of_bounds
    int big = 2147483647 + 1;    Undefined Overflow
    int first = table[0];        Not_constant
    v}

    The last one is as in C: what is in a variable is not a constant, even if
    its initializer is. *)

(** Why an operation has no value, as {!Arithmetic} says. *)
type undefined = Arithmetic.undefined =
  | Overflow
  | Division_by_zero
  | Not_a_number
  | Shift_count
  | Shift_of_negative
  | Does_not_fit
  | No_enumerator
  | Out_of_bounds
  | Outside of Integer.range
  | Null_pointer

type place_in_file = {
  function_ : string;
  file : Path.t;
      (** the `.clm` or the `.clmi` that it is in, from the directory of the
          file that is checked *)
  position : Source.Lines.position;  (** in that file *)
}
(** A statement of a function of another file. *)

(** Why a call of a function, where a constant is needed, has no value. *)
type call_failure =
  | Not_constexpr of string
      (** `f(1)`, where `f` is not `constexpr`, or is a function of C, by its
          name *)
  | Being_checked of Symbol.t
      (** a function whose body is being checked, and so needs its own value:
          `case f(1):` in the body of `f` *)
  | Stopped_at of { problem : Core_eval.problem; at : Source.Span.t }
      (** the evaluation stopped at the statement [at] of a function of this
          file *)
  | Stopped_in_another_file of {
      problem : Core_eval.problem;
      at : Source.Span.t;
          (** in this file: the call, or a statement of a function that it led
              to *)
      called : string;  (** the function of another file that [at] calls *)
      inside : place_in_file;
          (** where it stopped, in [called] or in a function that it led to *)
    }
      (** the evaluation stopped in a function of another file, which is also
          one that the `.clmi` of the module defines *)
  | Too_many_steps of int  (** it needs more than that many steps *)
  | Too_deep of int  (** it nests more calls than that *)
  | Stack_full of int
      (** the stack of the compiler is full with that many calls nested, fewer
          than the limit *)
  | Points_into_evaluation
      (** the result points to a local of the evaluation, which does not exist
          after it *)
  | Not_constant_result
      (** the result is only known when the program runs, as the address of an
          empty slice outside of a slice *)
  | C_function_result
      (** the result is a function of C, as `c::abs`, which is not implemented
          yet *)
  | Variable_argument
      (** an argument points to a variable of the module, as `&x`, which is not
          implemented yet *)
  | Slice_argument
      (** an argument is a slice that is not of a string literal, as [{ 1, 2 }],
          which is not implemented yet *)

(** An operand that cannot be in an integer constant expression, as
    {!Constant_operands} says. *)
type forbidden_operand =
  | Floating_operand of { whole : Ty.t }
      (** `0.5` in `int[0.5 > 0]`. [whole] is the type of all of the expression,
          `bool` here: a `constexpr` constant of it can have the value. *)
  | Does_not_fit
      (** `(int)1e300`, in a part that is not evaluated. What is evaluated is
          [Undefined Does_not_fit]. *)
  | Not_constexpr of string
      (** `plain(1)`, in a part that is not evaluated, where `plain` is not
          `constexpr` *)
  | Not_a_constant
      (** what is never a constant, in a part that is not evaluated: a variable,
          `s.x` or `p[0]`. Or a macro that C has no constant for, as `#define
          NOTHING (0.0 / 0.0)`. *)

type forbidden = {
  at : Source.Span.t;  (** of the operand *)
  operand : forbidden_operand;
}

type error =
  | Not_constant  (** It depends on what the program does. *)
  | Forbidden of forbidden  (** It has a value, and C does not allow it. *)
  | Undefined of undefined
  | Already_reported
      (** It has a [Typed.Invalid] in it, or calls a function with an error, so
          there is nothing more to say. *)
  | Call_failed of { call : Source.Span.t; failure : call_failure }
      (** the call at [call] has no value *)

type call =
  floating:Arithmetic.floating_rule ->
  Symbol.t ->
  (Ty.t * Typed.constant) list ->
  at:Typed.expr ->
  (Typed.constant, error) result
(** A function that runs a call of a function where a constant is needed.
    [call ~floating f args ~at] is the value of the call [at] of [f] with
    [args], each with its type. [floating] is the rule for the operators of
    floating types in it. *)

val eval : Typed.expr -> (Typed.constant, error) result
(** [eval e] is the value of [e]. A part that is not evaluated when the program
    runs is not looked at, so `true || 1 / 0 > 0` is true. A call has no value:
    where no constant is needed, as in `bool big = f(1) > 0;` in a function, it
    runs when the program runs. *)

val convert : Ty.t -> Typed.constant -> (Typed.constant, error) result
(** [convert into value] is the number [value] as an [into], as in a [Convert].
*)

(** Whether a type has exactly the value of a constant. *)
type exactness =
  | Exact
  | Another_number
      (** It converts to another integer, as -1 does to an `unsigned`, to a
          `bool` that is not the same number, as 2 does, or to an infinity, as
          1e60 does to a `float`. *)
  | Rounded
      (** It is between two numbers of a floating type, as 0.1 in a `float`. *)
  | Not_an_integer
      (** It is of a floating type, and an integer type or `bool` is asked for,
          whether the value is whole, as 2.0 is, or not, as 2.5 is. *)

val exactness : Typed.constant -> into:Ty.t -> exactness
(** [exactness value ~into] is whether C23 lets [value] be that of a `constexpr`
    constant of the type [into] (6.7.2), and if not, why. A type that is not
    arithmetic has the value as it is.

    {v
    constexpr unsigned char small = 200;    Exact
    constexpr unsigned all = -1;            Another_number: 4294967295
    constexpr float tenth = 0.1;            Rounded
    constexpr int two = 2.0;                Not_an_integer
    v}

    {!conversion} is the rule for all else, such as a variable. *)

val required : call:call -> Typed.expr -> (Typed.constant, error) result
(** [required ~call e] is the value of [e], which must be a constant, as that of
    a `constexpr` constant or the length of an array. It is [eval e] with two
    differences. A floating operator has the rule [Arithmetic.In_constant], so
    `0.0 / 0.0` is [Undefined Division_by_zero]. And a call of a function by its
    name is given to [call]:

    {v
    constexpr int twice(int n) { return n * 2; }
    constexpr int FOUR = twice(1) + 2;     call twice [(int, 1)] ~at:(twice(1)), + 2
    v} *)

val required_of_variable :
  call:call -> Typed.expr -> (Typed.constant, error) result
(** [required_of_variable ~call e] is [required ~call e] for [e], the
    initializer of a module's variable. A floating operator does what it does
    when the program runs, as in clang: `double infinite = 1.0 / 0.0;` is fine.
*)

val undefined_with :
  Ty.t ->
  Operator.arith ->
  lhs:Typed.constant option ->
  rhs:Typed.constant option ->
  undefined option
(** [undefined_with ty op ~lhs ~rhs] is what is undefined about [lhs op rhs] in
    the type [ty] when only one operand is known, whatever the other is:

    {v
    x / 0       Some Division_by_zero
    x << 40     Some Shift_count, for an int
    -1 << x     Some Shift_of_negative
    x + 1       None: it overflows for one x only
    v}

    It is [None] if both are known, which is for [eval], or neither. *)

(** What becomes of a constant in another type of numbers. *)
type conversion =
  | Fits
  | Becomes of Typed.constant
      (** another number, which a cast gives: `300` is 44 as an `unsigned char`
      *)
  | Has_no_value
      (** in that type, so that a cast fails too: `1e30` as an `int` *)

val conversion : Typed.constant -> into:Ty.t -> conversion
(** [conversion value ~into] is what the number [value] is in the type [into]:

    {v
    unsigned all = -1;         Fits
    unsigned char a = -129;    Becomes 127
    int i = 2.5;               Becomes 2
    float r = 0.1;             Fits: it is only rounded
    bool b = 2;                Fits
    v}

    A negative integer fits an unsigned type if the signed type of that width
    has it. So `-1` is a way to write a number with every bit set, and `-129` is
    a mistake for an `unsigned char`. *)

val position : Typed.expr -> at_most:int -> (int, error) result
(** [position e ~at_most] is the value of [e], which is an index or a bound of a
    slice. It is [Undefined Out_of_bounds] if that is negative or more than
    [at_most]: 3 for an index of an `int[4]`, and 4 for a bound of a slice of
    it. *)

val required_position :
  call:call -> Typed.expr -> at_most:int -> (int, error) result
(** [required_position ~call e ~at_most] is {!position} for an index that must
    be a constant, as that of a designator. Like {!required}, it gives a call in
    it to [call], and a division by zero or a NaN in it is an error
    ([Arithmetic.In_constant]):

    {v int[*] xs = { [twice(2)] = 7 };     call twice [(int, 2)] v} *)

val int_of : Typed.constant -> Z.t
(** [int_of value] is the number that an integer is, or 0 or 1 for a `bool`. It
    raises for any other [value]. *)

val truth : Typed.constant -> bool
(** [truth value] is whether [value] holds as a condition: whether a number is
    not zero, or a pointer is not null. It raises for a struct, an array or a
    slice, which cannot be conditions. *)

val is_null_constant : Typed.expr -> bool
(** [is_null_constant e] is whether C takes the integer [e] for a null pointer:
    if it is a constant that is zero, as `0`, `0L` and `1 - 1` are. A call or a
    variable is not, whatever its value. *)

val is_true : Typed.expr -> bool
(** [is_true condition] is whether [condition] is a constant that is true, so
    that the end of a loop on it is only reached by a `break`.

    A condition that was reported is taken to be true. Otherwise the loop could
    end there, and the reader would get a second error, for a missing `return`
    after it. *)
