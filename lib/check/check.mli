(** The type checker. It takes a module whose names are resolved, and gives the
    same module with a type on every expression, or says what is wrong with it.

    {v
    syntax tree      names           types of what the module
    (Ast.file)       (Resolve.t)     and its includes declare
         \               |           (Interface.t)
          \              |              /
           +-------------+-------------+
                         |
                     Check.run
                    /         \
             Typed.t           diagnostics
                |
              Lower
    v}

    For this function

    {v
    long scale(int n) {
        long big = n;
        return big;
    }
    v}

    the result has a tree with no syntax and no names in it. The conversion that
    the program leaves to the compiler is written out:

    {v
    Local big
      Convert : long
        Load (Variable n) : int
    Return
      Load (Variable big) : long
    v}

    {1 The parts}

    - {!Function} checks one function, {!Statement} goes through its body, and
      {!Expression} finds the types.
    - {!Flow} knows what holds at the point that they have reached, and
      {!Deferred} is a `defer` that waits for the end of its block.
    - {!Cases} reads the labels of a `switch`.
    - {!Constant} evaluates, and {!Failures} finds the checks that always fail.
      {!Constexpr_functions} runs the calls in a constant, {!Evaluated} converts
      what a `constexpr` function takes and gives, and {!Constexpr_body} checks
      what its body does.
    - {!Literal} and {!Text} read numbers and strings.
    - {!State} is what they share, and {!Errors} has all the messages. *)

val constant : Target.t -> Interface.constant_in_type
(** [constant target scope ~named purpose e] is the value of [e], a constant
    expression in a type that is written at module level, where [scope] has the
    names. [purpose] says what it is for: the length of an array, the value of
    an enumerator, the width of a bit-field or the index of a designator.

    {v
    constexpr int N = 4;
    type Size = enum { Small = 1, Large = Small * N };
    v}

    For `Small * N`, [named] gives `Small` as an `int` of 1, as its body is
    being read, and `N` as an `int` of 4, which gives 4. [e] is checked in a
    module that has only those values. It reads no other names, which is why the
    types of a module's interface can be known before its bodies are resolved.

    A name of a function or a variable is reported, as it has no value, and a
    name of a type is not implemented:

    {v
    int length = 3;
    int[length] xs;

    error: attempt to use a non-constant value in the length of an array
    v} *)

val eval_const : Target.t -> Interface.eval_const
(** [eval_const target scope ~named ~declared e] is the value of the initializer
    [e] of a `constexpr` constant, as [Interface.eval_const] says. [e] is
    checked as the initializer of a module's variable is, in a module that has
    only the values of the names in it, as for {!constant}:

    {v
    module limits = #include "limits";      limits::LIMIT is 64
    constexpr int HALF = limits::LIMIT / 2;  HALF is an int of 32
    v}

    A constant of another type than an integer type that is not an enum, a
    floating type, `bool` and `nullptr_t` is reported as not implemented. *)

(** Whether a call of a `constexpr` function runs where a constant is needed. *)
type calls = Constexpr_functions.calls =
  | Run of { steps : int; depth : int; file : Path.t; text : string }
      (** with at most [steps] steps for each constant, and at most [depth]
          calls nested in it. [file] is the `.clm` of the module and [text] its
          text, which a position in Core is of. *)
  | Skip
      (** An earlier phase has reported an error, which can be in a type that a
          function has, so no function may be lowered. Such a call has no value,
          and nothing is said about it. *)

val run :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  calls:calls ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** [run target module_ ~resolved ~interface ~calls file] type checks [file],
    the [.clm] of [module_], as [Modules] read it. [resolved] has what each name
    in it means, and [interface] the types of its own names and of those of the
    modules it includes.

    Where a constant is needed, a call of a `constexpr` function of the module
    runs at compile time, as [calls] says. The function is checked first if it
    has not been yet, and lowered alone ([Lower.function_alone]):

    {v
    constexpr int twice(int n) { return n * 2; }    checked and lowered here,
    int four = twice(2);                            for this call, which is 4
    v}

    The body of a `constexpr` function is checked against its mark
    ({!Constexpr_body}), and with its errors it does not run.

    The result has [Typed.Invalid] in it only where something was reported, by
    this phase or an earlier one. *)

val functors_of :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  calls:calls ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** [functors_of target module_ ~resolved ~interface ~calls file] is what {!run}
    gives, without what is outside of the functors of [file]. Only their bodies
    are checked, and the `constexpr` functions that a constant in them calls. It
    is for the code of an application in another module. [resolved] is as
    {!Resolve.for_functors} gives it. *)
