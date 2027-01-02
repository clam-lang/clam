(** Checks and evaluates an expression where the program needs a constant before
    the code around it is checked: in a type, and as the value of a `constexpr`
    constant.

    {v
    constexpr int LIMIT = 4;

    int main() {
        enum { SMALL = 1, LARGE = SMALL * LIMIT } size = SMALL;
        return (int)size;
    }
    v}

    `SMALL * LIMIT` is checked as any other expression, but in a module that has
    only the values of the names in it, and then evaluated:

    {v
    SMALL    an `int` of 1, as the body of the enum is being read
    LIMIT    an `int` of 4
    v}

    So this needs nothing of the function around it but what these names are,
    and at module level nothing of the types that are still being read.

    {!Constant} evaluates, and {!Expression} checks. *)

type around = {
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  origin : Symbol.Body_id.origin;  (** of the file *)
  call : Constant.call;  (** runs a call of a `constexpr` function *)
  bodies : Interface.Elaborate.bodies;
      (** the structs and the enums that are known *)
  aligned_typedef : Ty.slot -> string option;
      (** the [aligned_typedef] of [Interface.declarations], for a message *)
}
(** What a constant needs of what is around it, beside the names in it. *)

(** {1 In a function} *)

val in_type : State.t -> Interface.Elaborate.constant
(** [in_type st purpose e] is the value of [e], a constant in a type that is
    written in a function that [st] is checking, as the `N` of `int[N] xs`. It
    is the [constant] that [State.create] asks for. [purpose] says what it is
    for, for the message if it is none. *)

(** The type of a `constexpr` constant in a function. *)
type type_of_local =
  | Declared of Ty.slot  (** the `int` of `constexpr int N = 4;` *)
  | Inferred_by of Ast.var_decl
      (** `constexpr auto N = 4;`, which has the type of its value *)

val local :
  State.t ->
  Symbol.t ->
  name:Token.t ->
  type_of_local ->
  Ast.expr ->
  Interface.constant option
(** [local st symbol ~name type_ e] is the value of the constant [symbol] that
    the function being checked declares at [name], with the initializer [e]. It
    is kept in [st], so that what comes after can name it:

    {v
    void f(int n) {
        constexpr int N = 4;        4
        constexpr int M = N * 2;    8
        constexpr int K = n;        error: attempt to use a non-constant value in a constant
        constexpr int L = L + 1;    error: cycle detected when evaluating `L`
        constexpr unsigned A = -1;  error: constant does not fit in `unsigned int`
    }
    v}

    As in C23, a value that the type does not have exactly is an error
    ({!Constant.exactness}), and so is a `volatile` or a `restrict` constant.

    It is [None] when it has no value, which is reported here. A use of it says
    nothing more. *)

(** {1 At module level}

    Both functions are a part of what [Interface.read] asks for. See
    [Check.constexpr], which also has their errors. *)

val at_module_level : Target.t -> around -> Interface.constant_in_type
(** [at_module_level target around scope ~named purpose e] is the value of [e],
    a constant in a type that is written outside of functions, where [scope] has
    the names and [named] says what each is. *)

val initializer_ : Target.t -> around -> Interface.eval_const
(** [initializer_ target around scope ~named ~name ~declared e] is the value of
    [e], the initializer of the `constexpr` constant that is declared at [name]
    with the type [declared]. Its rules are those of {!local}. *)
