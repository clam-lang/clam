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

    - {!Statement} goes through the body of a function, and {!Expression} finds
      the types.
    - {!Flow} knows what holds at the point that they have reached, and
      {!Deferred} is a `defer` that waits for the end of its block.
    - {!Cases} reads the labels of a `switch`.
    - {!Constant} evaluates, and {!Failures} finds the checks that always fail.
    - {!Literal} and {!Text} read numbers and strings.
    - {!State} is what they share, and {!Errors} has all the messages. *)

val constant : Target.t -> Interface.Elaborate.constant
(** [constant target use ~names e] is the value of [e], a constant expression in
    a type. [use] says what it is for: the length of an array, the value of an
    enumerator, the width of a bit-field or the index of a designator.

    {v type Size = enum { Small = 1, Large = Small * 4 }; v}

    Here it is called twice: for `1` with no [names], and for `Small * 4` with
    `Small` as an `int` of 1, which gives 4.

    It reads no names but [names]. That is why the types of a module's interface
    can be known before its bodies are resolved. Any other name in [e] is
    reported as not implemented. *)

val evaluate_constant : Target.t -> Interface.evaluate_constant
(** [evaluate_constant target scope ~value_of ~declared e] is the value of the
    initializer [e] of a `constexpr` constant, as [Interface.evaluate_constant]
    says. [e] is checked as the initializer of a module's variable is, in a
    module that has only the values of the names in it:

    {v
    module limits = #include "limits";      limits::LIMIT is 64
    constexpr int HALF = limits::LIMIT / 2;  HALF is an int of 32
    v}

    A name that is not a value, such as a type in a cast, is reported as not
    implemented, and so is a constant of another type than an integer type that
    is not an enum, a floating type, `bool` and `nullptr_t`. *)

val run :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** [run target module_ ~resolved ~interface file] type checks [file], the
    [.clm] of [module_], as [Modules] read it. [resolved] has what each name in
    it means, and [interface] the types of its own names and of those of the
    modules it includes.

    The result has [Typed.Invalid] in it only where something was reported, by
    this phase or an earlier one. *)

val functors_of :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** [functors_of target module_ ~resolved ~interface file] is what {!run} gives,
    without what is outside of the functors of [file]. Only their bodies are
    checked. It is for the code of an application in another module. *)
