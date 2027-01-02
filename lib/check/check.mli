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
      {!Constant_expression} checks a constant in a type and the value of a
      `constexpr` constant, which are needed before what is around them.
      {!Constexpr_functions} runs the calls in a constant, {!Evaluated} converts
      what a `constexpr` function takes and gives, and {!Constexpr_body} checks
      what its body does.
    - {!Literal} and {!Text} read numbers and strings.
    - {!State} is what they share, and {!Errors} has all the messages. *)

type unknown_member = State.unknown_member = {
  name : Source.Span.t;  (** the `z` of `p.z` *)
  base : Ty.t;
      (** the type of `p`, as `Point**` or `Point*?`, also if `p` has no value
          yet *)
}
(** A name after a `.` that no member was found for. *)

(** Whether a call of a `constexpr` function runs where a constant is needed. *)
type calls = Constexpr_functions.calls =
  | Run of { steps : int; depth : int }
      (** with at most [steps] steps for each constant, and at most [depth]
          calls nested in it *)
  | Skip
      (** The names of the module have an error, or a module that it reaches has
          one, which can be in a type that a function has. So no function may be
          lowered. Such a call has no value, and nothing is said about it. *)

type source = Constexpr_functions.source = { path : Path.t; text : string }
(** The `.clm` of a module, which a position in Core is of. *)

type constexpr_functions = Constexpr_functions.checked
(** The `constexpr` functions of a module, checked. It is a value that nothing
    changes, and has no path in it. *)

type lowered_functions
(** The `constexpr` functions of a module in Core, for the files that include
    it. Each is lowered when the first constant calls it, and once for all of
    these files. *)

type of_modules = Symbol.Module_id.t -> lowered_functions
(** The `constexpr` functions of each module that a file reaches, which a
    constant in the file can call: those of the `.clmi`, or of the `.clm` if
    there is none. For a `.clm`, its own module gives those of its `.clmi`. It
    raises for a module that was not read. *)

val names : constexpr_functions -> Named.name list
(** [names functions] is what the check of [functions] noted of the names in
    them, as [Typed.t.names] has it for a whole file. *)

val locals : constexpr_functions -> Ty.slot Symbol.Map.t
(** [locals functions] is the type of each parameter and variable of
    [functions], and of each name that a `case` in them binds. *)

val constants : constexpr_functions -> Interface.constant Symbol.Map.t
(** [constants functions] is the value of each enumerator and `constexpr`
    constant that [functions] declare. *)

val unknown_members : constexpr_functions -> unknown_member list
(** [unknown_members functions] is the names after a `.` in [functions] that no
    member was found for. *)

val slice_member_names : string list
(** [slice_member_names] is the members that `.` finds in a slice: `ptr` and
    `len`. Those of a struct are [Ty.member_names]. *)

val functions_without_errors : constexpr_functions -> Typed.fn list
(** [functions_without_errors functions] is those of [functions] that have no
    error, in the order of the file. Those of a `.clmi` are defined in the C of
    its `.clm`, which takes them from here. *)

val for_others :
  constexpr_functions -> source -> Interface.t -> lowered_functions
(** [for_others functions source types] is what a file that includes a module
    gets of its [functions], with the types that the file with these functions
    knows. *)

val constexpr :
  Target.t ->
  loaded:Modules.Loaded.t ->
  Modules.t ->
  resolved:Resolve.t ->
  calls:calls ->
  of_modules:of_modules ->
  source ->
  Ast.file ->
  Interface.on_demand ->
  constexpr_functions Interface.checks
(** [constexpr target ~loaded module_ ~resolved ~calls ~of_modules source file]
    is what [Interface.read] needs for [file], the file of [module_], as its
    [checks]. [source] is the path and the text of [file]. [resolved] has what
    each name in the `constexpr` functions of [file] means, and [of_modules] the
    `constexpr` functions of other files.

    {1 A constant in a type}

    [constant scope ~named purpose e] of the result is the value of [e], a
    constant expression in a type that is written at module level, where [scope]
    has the names. [purpose] says what it is for: the length of an array, the
    value of an enumerator, the width of a bit-field or the index of a
    designator.

    {v
    constexpr int N = 4;
    type Size = enum { Small = 1, Large = Small * N };
    v}

    For `Small * N`, [named] gives `Small` as an `int` of 1, as its body is
    being read, and `N` as an `int` of 4, which gives 4. [e] is checked in a
    module that has only those values.

    A name of a variable is reported, as it has no value, and a name of a type
    is not implemented:

    {v
    int length = 3;
    int[length] xs;

    error: attempt to use a non-constant value in the length of an array
    v}

    {1 A `constexpr` constant}

    [eval_const scope ~named ~name ~declared e] is the value of the initializer
    [e] of the `constexpr` constant at [name]. [e] is checked as the initializer
    of a module's variable is, in a module that has only the values of the names
    in it:

    {v
    module limits = #include "limits";      limits::LIMIT is 64
    constexpr int HALF = limits::LIMIT / 2;  HALF is an int of 32
    v}

    A constant of another type than an integer type that is not an enum, a
    floating type, `bool` and `nullptr_t` is reported as not implemented. As in
    a function ({!Constant_expression.local}), its value must be one that the
    type has exactly, so `constexpr unsigned ALL = -1;` is an error.

    {1 The functions that they call}

    Both can call a `constexpr` function of [file]. It is checked then, when the
    types of the file are only half known, and what it names is read first:

    {v
    int[width()] row = {};                        calls `width`, which is checked,
    constexpr int width() { return 2 * HALF; }    and asks for `HALF`, which is
    constexpr int HALF = 8;                       evaluated
    v}

    [functions ()] checks the functions that no constant has called. *)

type checked_module = {
  typed : Typed.t;
  constants : Interface.constant Symbol.Map.t;
      (** the value of each enumerator and `constexpr` constant that a function
          of the module declares, for an editor. [typed] has the value in place
          of each use, and not the constants. *)
  unknown_members : unknown_member list;
      (** the names after a `.` in the functions of the module that no member
          was found for, in no order, for a completion in an editor *)
  diagnostics : Source.Diagnostic.t list;
}

val run :
  Target.t ->
  loaded:Modules.Loaded.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  real:Ty.substitution option ->
  constexpr:constexpr_functions ->
  of_modules:of_modules ->
  source ->
  Ast.file ->
  checked_module
(** [run target ~loaded module_ ~resolved ~interface ~real ~constexpr
     ~of_modules source file] type checks [file], the [.clm] of [module_], as
    [Modules] read it. [resolved] has what each name in it means, and
    [interface] the types of its own names and of those of the modules it
    includes. [real] is that of [Interface.file]. [constexpr] is what
    [Interface.read] gave with {!val-constexpr}: these functions are not checked
    again. [of_modules] is as it was there. [source] is the path and the text of
    [file].

    Where a constant is needed, a call of a `constexpr` function runs at compile
    time, as {!val-constexpr} was told. The function is lowered alone for the
    first call ([Lower.function_alone]):

    {v
    constexpr int twice(int n) { return n * 2; }    lowered here,
    int four = twice(2);                            for this call, which is 4
    v}

    The body of a `constexpr` function is checked against its mark
    ({!Constexpr_body}), and with its errors it does not run.

    The result has [Typed.Invalid] in it only where something was reported, by
    this phase or an earlier one. *)

val functors_of :
  Target.t ->
  loaded:Modules.Loaded.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  real:Ty.substitution option ->
  constexpr:constexpr_functions ->
  of_modules:of_modules ->
  source ->
  Ast.file ->
  checked_module
(** [functors_of target ~loaded module_ ~resolved ~interface ~real ~constexpr
     ~of_modules source file] is what {!run} gives, without what is outside of
    the functors of [file]. Only their bodies are checked. It is for the code of
    an application in another module. [resolved] is as {!Resolve.functors} gives
    it. *)
